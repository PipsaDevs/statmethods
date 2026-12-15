function getStoredTheme() {
  try { return localStorage.getItem("statmethods-theme"); } catch (e) { return null; }
}

function setStoredTheme(theme) {
  try { localStorage.setItem("statmethods-theme", theme); } catch (e) {}
}

function updateThemeUI(theme) {
  document.documentElement.setAttribute("data-theme", theme);
  var label = document.getElementById("themeToggleLabel");
  var btn = document.getElementById("themeToggle");
  if (label) label.textContent = (theme === "dark") ? "Light" : "Dark";
  if (btn) {
    var nextMode = (theme === "dark") ? "light" : "dark";
    btn.setAttribute("aria-label", "Switch to " + nextMode + " mode");
  }
}

function toggleTheme() {
  var current = document.documentElement.getAttribute("data-theme") || "light";
  var next = (current === "dark") ? "light" : "dark";
  setStoredTheme(next);
  updateThemeUI(next);
}

// Active view ("manual" or "wizard") and active wizard chapter filter ("all", "4", "5", "6")
var activeView = "manual";
var activeWizCh = "all";

function setActiveView(view) {
  activeView = (view === "wizard") ? "wizard" : "manual";
  var isWiz = activeView === "wizard";
  var mNav = document.getElementById("manualNav");
  var wNav = document.getElementById("wizardNav");
  var mView = document.getElementById("manualView");
  var wView = document.getElementById("wizardView");
  if (mNav) mNav.style.display = isWiz ? "none" : "";
  if (wNav) wNav.style.display = isWiz ? "" : "none";
  if (mView) mView.style.display = isWiz ? "none" : "";
  if (wView) wView.style.display = isWiz ? "" : "none";

  document.querySelectorAll(".mode-tab").forEach(function(btn) {
    var on = btn.getAttribute("data-view") === activeView;
    btn.classList.toggle("active", on);
    btn.setAttribute("aria-selected", on ? "true" : "false");
  });

  var input = document.getElementById("filterInput");
  if (input) {
    input.placeholder = isWiz
      ? "Search wizard statements, keywords, inputs (Ctrl+K, /)..."
      : "Filter functions (Ctrl+K, /)...";
  }
  filterList();
}

function setActiveWizCh(ch) {
  activeWizCh = ch || "all";
  document.querySelectorAll(".wiz-ch-pill").forEach(function(btn) {
    btn.classList.toggle("active", btn.getAttribute("data-ch") === activeWizCh);
  });
  filterList();
}

// Tag chosen with the "Show only" buttons ("" = show every function)
var activeTag = "";

function hasActiveTag(el) {
  if (!activeTag) return true;
  return (el.getAttribute("data-tags") || "").split(" ").indexOf(activeTag) !== -1;
}

function setActiveTag(tag) {
  activeTag = (activeTag === tag) ? "" : tag;
  document.querySelectorAll(".tag-filter").forEach(function(btn) {
    var on = btn.getAttribute("data-tag") === activeTag;
    btn.classList.toggle("active", on);
    btn.setAttribute("aria-pressed", on ? "true" : "false");
  });
  filterList();
}

function filterList() {
  var input = document.getElementById("filterInput");
  var clearBtn = document.getElementById("clearSearch");
  var q = input ? input.value.trim().toLowerCase() : "";

  if (clearBtn) clearBtn.style.display = q ? "block" : "none";

  if (activeView === "wizard") {
    var wizVisible = 0;
    document.querySelectorAll(".wiz-ch-section").forEach(function(sec) {
      var ch = sec.getAttribute("data-ch");
      var chOk = (activeWizCh === "all" || ch === activeWizCh);
      var secMatches = 0;
      sec.querySelectorAll(".wiz-card").forEach(function(card) {
        var match = chOk && (!q || card.textContent.toLowerCase().indexOf(q) !== -1);
        card.style.display = match ? "" : "none";
        if (match) { secMatches++; wizVisible++; }
      });
      sec.style.display = (secMatches > 0) ? "" : "none";
    });

    document.querySelectorAll(".wiz-nav-group").forEach(function(group) {
      var ch = group.getAttribute("data-ch");
      var chOk = (activeWizCh === "all" || ch === activeWizCh);
      var groupMatches = 0;
      group.querySelectorAll(".nav-sublist li").forEach(function(li) {
        var id = (li.querySelector("a") ? li.querySelector("a").getAttribute("href").slice(1) : "");
        var card = id ? document.getElementById(id) : null;
        var visible = chOk && (card ? card.style.display !== "none" : (!q || li.textContent.toLowerCase().indexOf(q) !== -1));
        li.style.display = visible ? "" : "none";
        if (visible) groupMatches++;
      });
      group.style.display = (groupMatches > 0) ? "" : "none";
    });

    var wNoRes = document.getElementById("wizNoResults");
    if (wNoRes) wNoRes.style.display = (wizVisible === 0) ? "block" : "none";
    return;
  }

  var totalVisible = 0;
  document.querySelectorAll("#manualView .file-section").forEach(function(sec) {
    var fileName = (sec.getAttribute("data-file") || "").toLowerCase();
    var secMatches = 0;

    sec.querySelectorAll(".fn-card").forEach(function(card) {
      var fnName = (card.getAttribute("data-fn") || "").toLowerCase();
      var cardText = card.textContent.toLowerCase();
      var match = hasActiveTag(card) && (!q || fnName.indexOf(q) !== -1 || fileName.indexOf(q) !== -1 || cardText.indexOf(q) !== -1);

      card.style.display = match ? "" : "none";
      if (match) { secMatches++; totalVisible++; }
    });
    sec.style.display = (secMatches > 0) ? "" : "none";
  });

  document.querySelectorAll("#manualNav .nav-file-section").forEach(function(group) {
    var fileName = (group.getAttribute("data-file") || "").toLowerCase();
    var groupMatches = 0;

    group.querySelectorAll(".nav-sublist li").forEach(function(li) {
      var fnName = (li.getAttribute("data-fn") || li.textContent).toLowerCase();
      var tags = (li.getAttribute("data-tags") || "").toLowerCase();
      var match = hasActiveTag(li) && (!q || fnName.indexOf(q) !== -1 || fileName.indexOf(q) !== -1 || tags.indexOf(q) !== -1);
      li.style.display = match ? "" : "none";
      if (match) groupMatches++;
    });
    group.style.display = (groupMatches > 0 || (q && !activeTag && fileName.indexOf(q) !== -1)) ? "" : "none";
  });

  var noRes = document.getElementById("noResults");
  if (noRes) noRes.style.display = (totalVisible === 0 && (q !== "" || activeTag)) ? "block" : "none";
}

function clearSearch() {
  var input = document.getElementById("filterInput");
  if (input) {
    input.value = "";
    filterList();
    input.focus();
  }
}

document.addEventListener("DOMContentLoaded", function() {
  var activeTheme = document.documentElement.getAttribute("data-theme") || "light";
  updateThemeUI(activeTheme);

  var btn = document.getElementById("themeToggle");
  if (btn) btn.addEventListener("click", toggleTheme);

  document.querySelectorAll(".mode-tab").forEach(function(tabBtn) {
    tabBtn.addEventListener("click", function() { setActiveView(tabBtn.getAttribute("data-view")); });
  });

  document.querySelectorAll(".wiz-ch-pill").forEach(function(pillBtn) {
    pillBtn.addEventListener("click", function() { setActiveWizCh(pillBtn.getAttribute("data-ch")); });
  });

  document.querySelectorAll(".tag-filter").forEach(function(tagBtn) {
    tagBtn.addEventListener("click", function() { setActiveTag(tagBtn.getAttribute("data-tag")); });
  });

  if (window.location.hash && window.location.hash.indexOf("#wiz-") === 0) {
    setActiveView("wizard");
  }

  document.addEventListener("keydown", function(e) {
    if ((e.key === "/" || (e.ctrlKey && e.key.toLowerCase() === "k")) && document.activeElement !== document.getElementById("filterInput")) {
      e.preventDefault();
      var fi = document.getElementById("filterInput");
      if (fi) { fi.focus(); fi.select(); }
    } else if (e.key === "Escape" && document.activeElement === document.getElementById("filterInput")) {
      clearSearch();
    }
  });
});
