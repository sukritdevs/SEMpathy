(function () {
  "use strict";
  window.SEMpathy = {
    go: function (value) {
      if (window.Shiny) Shiny.setInputValue("main_nav", value, { priority: "event" });
      document.querySelector(".sem-sidebar")?.classList.remove("is-open");
      window.scrollTo({ top: 0, behavior: "smooth" });
    },
    openProjects: function () {
      if (window.Shiny) Shiny.setInputValue("open_projects_modal", Date.now(), { priority: "event" });
    },
    quickSave: function () {
      if (window.Shiny) Shiny.setInputValue("quick_save", Date.now(), { priority: "event" });
    },
    toggleSidebar: function () {
      document.querySelector(".sem-sidebar")?.classList.toggle("is-open");
    }
  };

  function clientId() {
    var key = "sempathy_client_id";
    var id;
    try { id = localStorage.getItem(key); } catch (e) {}
    if (!id) {
      id = (window.crypto && crypto.randomUUID) ? crypto.randomUUID() : String(Date.now()) + Math.random().toString(16).slice(2);
      try { localStorage.setItem(key, id); } catch (e) {}
    }
    return id;
  }

  document.addEventListener("DOMContentLoaded", function () {
    var search = document.getElementById("sem-nav-search");
    if (search) search.addEventListener("input", function () {
      var term = search.value.trim().toLowerCase();
      document.querySelectorAll(".sem-nav-item").forEach(function (item) {
        item.hidden = term && !item.textContent.toLowerCase().includes(term);
      });
      document.querySelectorAll(".sem-nav-group-title").forEach(function (label) {
        var next = label.nextElementSibling;
        label.hidden = !!term && (!next || next.hidden);
      });
    });
    document.addEventListener("keydown", function (event) {
      var key = event.key.toLowerCase();
      if ((event.ctrlKey || event.metaKey) && key === "k") {
        event.preventDefault(); search?.focus(); search?.select();
      }
      if ((event.ctrlKey || event.metaKey) && key === "s") {
        event.preventDefault(); window.SEMpathy.quickSave();
      }
      if (key === "escape") document.querySelector(".sem-sidebar")?.classList.remove("is-open");
    });
    if (window.Shiny) {
      $(document).on("shiny:sessioninitialized", function () {
        Shiny.setInputValue("client_id", clientId(), { priority: "event" });
      });
    }
  });
})();
