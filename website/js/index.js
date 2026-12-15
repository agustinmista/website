"use strict";

(function () {
  var STORAGE_KEY = "theme";
  var root = document.documentElement;
  var media =
    window.matchMedia && window.matchMedia("(prefers-color-scheme: dark)");

  function storedTheme() {
    try {
      var value = window.localStorage.getItem(STORAGE_KEY);
      return value === "light" || value === "dark" ? value : null;
    } catch (e) {
      return null;
    }
  }

  function currentTheme() {
    return root.getAttribute("data-theme") === "dark" ? "dark" : "light";
  }

  function preferredTheme() {
    return media && media.matches ? "dark" : "light";
  }

  function updateMeta(theme) {
    var meta = document.querySelector('meta[name="theme-color"]');
    if (meta) {
      meta.setAttribute("content", theme === "dark" ? "#1c1915" : "#f4efe3");
    }
  }

  function updateThemeButton(theme) {
    var button = document.getElementById("theme-toggle");
    if (!button) {
      return;
    }
    var dark = theme === "dark";
    button.setAttribute("aria-pressed", dark ? "true" : "false");
    button.setAttribute(
      "aria-label",
      dark ? "Switch to light theme" : "Switch to dark theme"
    );
    var label = button.querySelector(".theme-toggle-label");
    if (label) {
      label.textContent = dark ? "Dark" : "Light";
    }
  }

  function utterancesTheme(theme) {
    return theme === "dark" ? "photon-dark" : "github-light";
  }

  var utteranceConfig = null;

  function utteranceDefaults() {
    return {
      src: "https://utteranc.es/client.js",
      repo: "agustinmista/website",
      "issue-term": "pathname",
      label: "post",
      crossorigin: "anonymous",
    };
  }

  function captureUtteranceConfig(script) {
    return {
      src: script.getAttribute("src") || "https://utteranc.es/client.js",
      repo:
        script.getAttribute("repo") || utteranceDefaults().repo,
      "issue-term":
        script.getAttribute("issue-term") ||
        utteranceDefaults()["issue-term"],
      label: script.getAttribute("label") || utteranceDefaults().label,
      crossorigin:
        script.getAttribute("crossorigin") ||
        utteranceDefaults().crossorigin,
    };
  }

  function syncUtterances(theme, rebuild) {
    var script = document.querySelector(
      'script[src*="utteranc.es/client.js"]'
    );
    var container =
      document.getElementById("comments") || (script && script.parentNode);
    if (!container) {
      return;
    }

    if (script && !utteranceConfig) {
      utteranceConfig = captureUtteranceConfig(script);
    }
    if (!utteranceConfig) {
      utteranceConfig = utteranceDefaults();
    }

    var target = utterancesTheme(theme);
    var scriptChanged = false;
    if (script && script.getAttribute("theme") !== target) {
      script.setAttribute("theme", target);
      scriptChanged = true;
    }

    if (!rebuild) {
      return;
    }

    var rendered = container.querySelector(
      "iframe.utterances-frame, .utterances, iframe[src*='utteranc.es']"
    );
    if (!rendered && (!script || !scriptChanged)) {
      return;
    }

    if (rendered && rendered.parentNode) {
      rendered.parentNode.removeChild(rendered);
    }
    if (script && script.parentNode) {
      script.parentNode.removeChild(script);
    }

    var fresh = document.createElement("script");
    fresh.setAttribute("src", utteranceConfig.src);
    fresh.setAttribute("repo", utteranceConfig.repo);
    fresh.setAttribute("issue-term", utteranceConfig["issue-term"]);
    fresh.setAttribute("label", utteranceConfig.label);
    fresh.setAttribute("crossorigin", utteranceConfig.crossorigin);
    fresh.setAttribute("theme", target);
    fresh.async = true;
    container.appendChild(fresh);
  }

  function applyTheme(theme, persist) {
    root.setAttribute("data-theme", theme);
    root.style.colorScheme = theme;
    if (persist) {
      try {
        window.localStorage.setItem(STORAGE_KEY, theme);
      } catch (e) {}
    }
    updateThemeButton(theme);
    updateMeta(theme);
  }

  function initTheme() {
    var initial = root.getAttribute("data-theme") || preferredTheme();
    applyTheme(initial, false);
    syncUtterances(initial, false);

    var button = document.getElementById("theme-toggle");
    if (button) {
      button.addEventListener("click", function () {
        var next = currentTheme() === "dark" ? "light" : "dark";
        applyTheme(next, true);
        syncUtterances(next, true);
      });
    }

    if (media) {
      var onSchemeChange = function (event) {
        if (!storedTheme()) {
          var next = event.matches ? "dark" : "light";
          applyTheme(next, false);
          syncUtterances(next, true);
        }
      };
      if (media.addEventListener) {
        media.addEventListener("change", onSchemeChange);
      } else if (media.addListener) {
        media.addListener(onSchemeChange);
      }
    }
  }

  function updateNavHrefs() {
    var nav = document.getElementById("site-nav");
    if (!nav) {
      return;
    }
    var currentPath = window.location.pathname
      .replace(/\/index\.html$/, "")
      .replace(/\/+$/, "");
    var onHome = currentPath === "" || currentPath === "/";

    if (onHome) {
      return;
    }

    var links = nav.querySelectorAll("a[data-archive]");
    for (var i = 0; i < links.length; i++) {
      var override = (links[i].getAttribute("data-archive") || "").trim();
      var path = override;
      if (!path) {
        var anchor = (links[i].getAttribute("href") || "").split("#")[1];
        if (!anchor) {
          continue;
        }
        path = "/" + anchor.replace(/^\/+/, "");
      }
      if (path.charAt(0) !== "/") {
        path = "/" + path;
      }
      links[i].setAttribute("href", path);
    }
  }

  function highlightNav() {
    var nav = document.getElementById("site-nav");
    if (!nav) {
      return;
    }
    var currentPath = window.location.pathname
      .replace(/\/index\.html$/, "")
      .replace(/\/+$/, "");
    if (!currentPath) {
      currentPath = "/";
    }

    var links = nav.querySelectorAll("a[href]");
    for (var i = 0; i < links.length; i++) {
      var target = new URL(links[i].href, window.location.href).pathname
        .replace(/\/index\.html$/, "")
        .replace(/\/+$/, "");
      if (!target) {
        target = "/";
      }
      if (
        target !== "/" &&
        (currentPath === target || currentPath.indexOf(target + "/") === 0)
      ) {
        links[i].setAttribute("aria-current", "page");
      }
    }
  }

  function init() {
    initTheme();
    updateNavHrefs();
    highlightNav();
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init);
  } else {
    init();
  }
})();
