/* Browser-version ("lite") additions for SEMpathy. Loaded only by the lite build.
 *  - a slim banner pointing to the full version, and a LITE tag next to the name
 *  - options that cannot work in the browser are crossed out and open a short dialog
 *  - tells the loading screen (parent page) when the app is ready
 */
(function () {
  "use strict";
  var FULL_URL = "__FULL_URL__";

  var FEATURES = {
    dsem: {
      name: "DSEM (diary and experience-sampling data)",
      why: "DSEM is estimated with Stan, a sampler that web browsers can't run yet, and the run happens in a separate background process, which a browser tab can't start. Panel models (RI-CLPM, CLPM and panel networks) still work here."
    },
    word: {
      name: "Word (.docx) report",
      why: "The package that writes Word files doesn't finish its work inside a web browser yet. The Method and Results text, the replication script and all tables as files still download here (the results bundle comes without the Word file)."
    }
  };

  // Practice datasets that only make sense with a locked feature.
  var LOCKED_EXAMPLES = { diary: "dsem", helpseeking: "dsem" };

  // Which elements to lock. Controls are rendered later by Shiny, so these are re-checked
  // whenever the page changes.
  var RULES = [
    { sel: 'input[type="radio"][name$="lon_shape"][value="diary"]', key: "dsem" },
    { sel: '.nav a[data-value="lon_dsem"]', key: "dsem", tab: true },
    { sel: 'a[id$="download_apa_report"]', key: "word" }
  ];

  function el(tag, attrs, children) {
    var e = document.createElement(tag);
    Object.keys(attrs || {}).forEach(function (k) {
      if (k === "text") e.textContent = attrs[k];
      else if (k === "class") e.className = attrs[k];
      else e.setAttribute(k, attrs[k]);
    });
    (children || []).forEach(function (c) { e.appendChild(c); });
    return e;
  }

  // ---- dialog -------------------------------------------------------------------------------
  var openDialog = null;
  function closeDialog() {
    if (!openDialog) return;
    document.removeEventListener("keydown", openDialog.onKey, true);
    openDialog.root.remove();
    if (openDialog.prev && openDialog.prev.focus) openDialog.prev.focus();
    openDialog = null;
  }
  function showDialog(title, bodyNodes) {
    closeDialog();
    var prev = document.activeElement;
    var cta = el("a", { class: "lite-cta", href: FULL_URL, target: "_blank", rel: "noopener", text: "Get the free full version" });
    var close = el("button", { type: "button", class: "lite-btn-quiet", text: "Close" });
    var card = el("div", { class: "lite-dialog", role: "dialog", "aria-modal": "true", "aria-label": title }, [
      el("h2", { text: title })
    ].concat(bodyNodes, [
      el("p", { class: "lite-small", text: "Free, no account needed. Download it, unzip it and double-click to start. The first start installs R packages (once); after that it opens in under a minute." }),
      el("div", { class: "lite-actions" }, [close, cta])
    ]));
    var root = el("div", { class: "lite-backdrop" }, [card]);
    function onKey(e) { if (e.key === "Escape") { e.stopPropagation(); closeDialog(); } }
    root.addEventListener("mousedown", function (e) { if (e.target === root) closeDialog(); });
    close.addEventListener("click", closeDialog);
    document.addEventListener("keydown", onKey, true);
    document.body.appendChild(root);
    openDialog = { root: root, onKey: onKey, prev: prev };
    cta.focus();
  }

  function showFeature(key) {
    var f = FEATURES[key];
    if (!f) return;
    showDialog(f.name + " isn't in the lite version", [el("p", { text: f.why })]);
  }

  function showOverview() {
    showDialog("What's different in the lite version?", [
      el("p", { text: "SEMpathy normally runs on your own computer. Here it runs inside your browser, which can't run every statistics package yet and gives it only one processor core." }),
      el("p", { class: "lite-label", text: "Not available here (shown crossed out):" }),
      el("ul", { class: "lite-list" }, Object.keys(FEATURES).map(function (k) { return el("li", { text: FEATURES[k].name }); })),
      el("p", { class: "lite-label", text: "Slower here:" }),
      el("ul", { class: "lite-list" }, [
        el("li", { text: "Bootstrapped mediation and anything else that resamples" }),
        el("li", { text: "Latent moderation and panel networks on large datasets" })
      ]),
      el("p", { class: "lite-label", text: "Saving:" }),
      el("ul", { class: "lite-list" }, [
        el("li", { text: "Projects saved here last until you close or reload the tab. To keep one, download it as a .sempathy file (Projects) and open it again later, here or in the full version." })
      ])
    ]);
  }

  // ---- locking ------------------------------------------------------------------------------
  function badge(extra) { return el("span", { class: "lite-badge" + (extra ? " " + extra : ""), text: "Full version only" }); }

  function mark(node, key, tab) {
    if (node.getAttribute("data-lite-locked")) return;
    node.setAttribute("data-lite-locked", key);
    node.setAttribute("aria-disabled", "true");
    if (tab) {
      node.classList.add("lite-locked");
      var text = el("span", { class: "lite-strike", text: node.textContent });
      node.textContent = "";
      node.appendChild(text);
      node.appendChild(badge());
      return;
    }
    var label = node.closest("label");
    var textNode = label ? (label.querySelector(".sem-option strong") || label.querySelector("span") || label) : node;
    textNode.classList.add("lite-strike");
    (label || node).classList.add("lite-locked");
    textNode.insertAdjacentElement("afterend", badge());
    if (node.type === "radio" || node.type === "checkbox") node.checked = false;
  }

  function lockExamples() {
    Object.keys(LOCKED_EXAMPLES).forEach(function (key) {
      document.querySelectorAll('[onclick*="loadExample(\'' + key + '\')"]').forEach(function (btn) {
        if (btn.getAttribute("data-lite-locked")) return;
        btn.setAttribute("data-lite-locked", LOCKED_EXAMPLES[key]);
        btn.classList.add("lite-locked", "lite-locked-card");
        var title = btn.querySelector("strong");
        if (title) {
          title.classList.add("lite-strike");
          title.insertAdjacentElement("afterend", badge("lite-badge-card"));
        }
      });
    });
  }

  function scan() {
    RULES.forEach(function (r) {
      document.querySelectorAll(r.sel).forEach(function (node) { mark(node, r.key, r.tab); });
    });
    lockExamples();
  }

  function lockedFrom(t) {
    if (!t || !t.closest) return null;
    var hit = t.closest("[data-lite-locked]");
    if (hit) return hit;
    var label = t.closest("label");
    return label ? label.querySelector("[data-lite-locked]") : null;
  }

  function block(e) {
    var hit = lockedFrom(e.target);
    if (!hit) return;
    e.preventDefault();
    e.stopPropagation();
    if (e.type === "click") showFeature(hit.getAttribute("data-lite-locked"));
  }

  // Practice data reaches the app through SEMpathy.loadExample, also from keyboard shortcuts.
  function guardExamples() {
    if (!window.SEMpathy || typeof SEMpathy.loadExample !== "function" || SEMpathy.loadExample.liteGuarded) return;
    var open = SEMpathy.loadExample;
    SEMpathy.loadExample = function (key) {
      if (LOCKED_EXAMPLES[key]) { showFeature(LOCKED_EXAMPLES[key]); return; }
      return open.apply(this, arguments);
    };
    SEMpathy.loadExample.liteGuarded = true;
  }

  // ---- banner and tag -------------------------------------------------------------------------
  function addBanner() {
    if (document.getElementById("lite-bar")) return true;
    var host = document.querySelector(".sem-main-column");
    if (!host) return false;
    var more = el("button", { type: "button", class: "lite-link", text: "What's different?" });
    more.addEventListener("click", showOverview);
    var bar = el("div", { id: "lite-bar", role: "region", "aria-label": "About the lite version" }, [
      el("span", { class: "lite-pill", text: "LITE" }),
      el("span", { class: "lite-msg", text: "Browser version of SEMpathy. Your data never leaves this computer." }),
      more,
      el("span", { class: "lite-spacer" }),
      el("a", { class: "lite-cta", href: FULL_URL, target: "_blank", rel: "noopener", text: "Get the free full version" })
    ]);
    host.insertBefore(bar, host.firstChild);
    return true;
  }

  function tagBrand() {
    var name = document.querySelector(".sem-brand-text strong");
    if (!name || name.querySelector(".lite-pill-nav")) return;
    name.appendChild(el("span", { class: "lite-pill lite-pill-nav", text: "LITE" }));
  }

  // ---- start up -----------------------------------------------------------------------------
  var told = false;
  function tick() {
    tagBrand();
    guardExamples();
    var haveBar = addBanner();
    scan();
    if (!told && haveBar && document.querySelector(".sem-nav-item")) {
      told = true;
      try { window.parent.postMessage({ type: "sempathy-ready" }, "*"); } catch (e) { /* not framed */ }
    }
  }

  document.addEventListener("click", block, true);
  document.addEventListener("mousedown", block, true);
  var queued = false;
  new MutationObserver(function () {
    if (queued) return;
    queued = true;
    requestAnimationFrame(function () { queued = false; tick(); });
  }).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener("DOMContentLoaded", tick);
  tick();
})();
