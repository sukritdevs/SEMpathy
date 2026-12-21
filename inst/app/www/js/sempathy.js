(function () {
  "use strict";

  var calm = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  var glide = calm ? "auto" : "smooth";

  function send(name, value) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, value, { priority: "event" });
  }
  function store(key, value) {
    try {
      if (value === undefined) return localStorage.getItem(key);
      localStorage.setItem(key, value);
    } catch (e) { return null; }
  }
  function sidebar() { return document.querySelector(".sem-sidebar"); }

  window.SEMpathy = {
    go: function (value) {
      send("main_nav", value);
      sidebar()?.classList.remove("is-open");
    },
    loadExample: function (key) { send("load_example", key); },
    openProjects: function () { send("open_projects_modal", Date.now()); },
    quickSave: function () { send("quick_save", Date.now()); },
    toggleSidebar: function () { sidebar()?.classList.toggle("is-open"); },
    toggleGuides: function () { setGuides(document.body.classList.contains("hide-guides")); },
    copyFrom: function (id) {
      var el = document.getElementById(id);
      if (el && navigator.clipboard) navigator.clipboard.writeText(el.innerText);
    },
    copy: function (button) {
      var text = button.getAttribute("data-copy") || "";
      var done = function () { button.textContent = "Copied"; setTimeout(function () { button.textContent = "Copy"; }, 1500); };
      if (navigator.clipboard) navigator.clipboard.writeText(text).then(done, function () {});
    }
  };

  function setGuides(show) {
    document.body.classList.toggle("hide-guides", !show);
    store("sempathy_guides", show ? "on" : "off");
    var button = document.getElementById("sem-guides-toggle");
    if (button) button.setAttribute("aria-checked", String(show));
  }

  function clientId() {
    var id = store("sempathy_client_id");
    if (!id) {
      id = (window.crypto && crypto.randomUUID) ? crypto.randomUUID() : String(Date.now()) + Math.random().toString(16).slice(2);
      store("sempathy_client_id", id);
    }
    return id;
  }

  // ── Blocks that appear once their inputs exist ─────────────────────────────
  // Shiny does not draw outputs inside hidden elements, so it has to be told on reveal.
  var flags = {};
  function applyFlags(root) {
    (root || document).querySelectorAll(".sem-when").forEach(function (el) {
      var show = el.dataset.when ? !!flags[el.dataset.when] : !flags[el.dataset.unless];
      if (Object.keys(flags).length === 0) show = false;
      if (show === !el.hidden) return;
      el.hidden = !show;
      $(el).trigger(show ? "shown" : "hidden");
    });
    document.querySelectorAll("details[data-open-unless]").forEach(function (el) {
      var loaded = String(!!flags[el.dataset.openUnless]);
      if (el.dataset.state === loaded) return;   // leave it as the user put it
      el.dataset.state = loaded;
      el.open = loaded === "false";
    });
    alignTables();
  }

  // Tables drawn while hidden measure their columns wrongly; measure again once visible.
  var aligning;
  function alignTables() {
    clearTimeout(aligning);
    aligning = setTimeout(function () {
      if ($.fn.dataTable) $.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
    }, 250);
  }

  // ── Help next to the control ───────────────────────────────────────────────
  var tipCount = 0;
  function decorate(root) {
    var tips = window.SEMPATHY_TIPS || {};
    Object.keys(tips).forEach(function (id) {
      var el = document.getElementById(id);
      if (!el || (root !== document && !root.contains(el)) || el.dataset.semTip) return;
      el.dataset.semTip = "1";
      if (el.matches("button, a")) { el.title = tips[id]; return; }
      var holder = el.closest(".shiny-input-container") || el.parentElement;
      var label = holder && (holder.querySelector(".control-label, label") || holder);
      if (!label) return;
      var button = document.createElement("button");
      var text = document.createElement("span");
      text.id = "sem-tip-" + (++tipCount);
      text.className = "sem-tip-text";
      text.hidden = true;
      text.textContent = tips[id];
      button.type = "button";
      button.className = "sem-tip";
      button.textContent = "i";
      button.setAttribute("aria-label", "About " + label.textContent.trim());
      button.setAttribute("aria-expanded", "false");
      button.setAttribute("aria-controls", text.id);
      // A click, not a hover: works on touch screens and with a keyboard, and stays open to read.
      button.addEventListener("click", function (event) {
        event.preventDefault();
        event.stopPropagation();
        text.hidden = !text.hidden;
        button.setAttribute("aria-expanded", String(!text.hidden));
      });
      label.insertAdjacentElement("afterend", text);
      label.insertAdjacentElement("afterend", button);
    });
  }

  function filterNav(term) {
    document.querySelectorAll(".sem-nav-item").forEach(function (item) {
      item.hidden = !!term && !(item.textContent + " " + item.title).toLowerCase().includes(term);
    });
    document.querySelectorAll(".sem-nav-group-title").forEach(function (title) {
      var next = title.nextElementSibling, any = false;
      while (next && !next.classList.contains("sem-nav-group-title")) { any = any || !next.hidden; next = next.nextElementSibling; }
      title.hidden = !any;
    });
  }

  function filterGlossary(term) {
    var total = 0;
    document.querySelectorAll(".sem-glossary-group").forEach(function (group) {
      var shown = 0;
      group.querySelectorAll(".sem-term").forEach(function (el) {
        el.hidden = !!term && !el.textContent.toLowerCase().includes(term);
        if (!el.hidden) shown++;
      });
      group.hidden = shown === 0;
      total += shown;
    });
    var none = document.getElementById("sem-glossary-none");
    if (none) none.hidden = total > 0;
  }

  document.addEventListener("DOMContentLoaded", function () {
    setGuides(store("sempathy_guides") !== "off");
    decorate(document);

    var search = document.getElementById("sem-nav-search");
    if (search) {
      search.addEventListener("input", function () { filterNav(search.value.trim().toLowerCase()); });
      search.addEventListener("keydown", function (event) {
        if (event.key !== "Enter") return;
        var first = document.querySelector(".sem-nav-item:not([hidden])");
        if (!first) return;
        search.value = "";
        filterNav("");
        first.click();
      });
    }
    document.getElementById("sem-glossary-filter")?.addEventListener("input", function (event) {
      filterGlossary(event.target.value.trim().toLowerCase());
    });

    document.addEventListener("keydown", function (event) {
      var key = (event.key || "").toLowerCase(), mod = event.ctrlKey || event.metaKey;
      if (mod && key === "k") { event.preventDefault(); search?.focus(); search?.select(); }
      if (mod && key === "s") { event.preventDefault(); window.SEMpathy.quickSave(); }
      if (key === "escape") sidebar()?.classList.remove("is-open");
    });
  });

  $(document).on("shiny:sessioninitialized", function () {
    send("client_id", clientId());
    Shiny.addCustomMessageHandler("appFlags", function (next) { flags = next; applyFlags(); });
    Shiny.addCustomMessageHandler("scrollTop", function (_) {
      window.scrollTo({ top: 0, behavior: glide });
    });
    // Waits for the target, which is often drawn by the same click.
    Shiny.addCustomMessageHandler("scrollTo", function (id) {
      setTimeout(function () {
        document.getElementById(id)?.scrollIntoView({ block: "start", behavior: glide });
      }, 350);
    });
  });

  // Content drawn later can contain flagged blocks and controls with help.
  $(document).on("shiny:value shiny:bound", function (event) {
    if (!event.target || !event.target.querySelectorAll) return;
    setTimeout(function () { applyFlags(event.target); decorate(event.target); alignTables(); }, 0);
  });
  $(document).on("shown.bs.tab toggle", alignTables);
})();
