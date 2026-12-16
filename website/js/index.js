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
      dark ? "Switch to light theme" : "Switch to dark theme",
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
      repo: script.getAttribute("repo") || utteranceDefaults().repo,
      "issue-term":
        script.getAttribute("issue-term") || utteranceDefaults()["issue-term"],
      label: script.getAttribute("label") || utteranceDefaults().label,
      crossorigin:
        script.getAttribute("crossorigin") || utteranceDefaults().crossorigin,
    };
  }

  function syncUtterances(theme, rebuild) {
    var script = document.querySelector('script[src*="utteranc.es/client.js"]');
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
      "iframe.utterances-frame, .utterances, iframe[src*='utteranc.es']",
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

  function initPhotoFilters() {
    var buttons = document.querySelectorAll("[data-photo-filter]");
    var cards = document.querySelectorAll(".photo-collection-card");
    if (!buttons.length || !cards.length) {
      return;
    }

    function applyFilter(filter) {
      for (var i = 0; i < buttons.length; i++) {
        var active = buttons[i].getAttribute("data-photo-filter") === filter;
        buttons[i].classList.toggle("is-active", active);
        buttons[i].setAttribute("aria-pressed", active ? "true" : "false");
      }
      for (var j = 0; j < cards.length; j++) {
        var tags = (cards[j].getAttribute("data-tags") || "").split("|");
        var show = filter === "*" || tags.indexOf(filter) !== -1;
        cards[j].hidden = !show;
      }
    }

    for (var k = 0; k < buttons.length; k++) {
      buttons[k].addEventListener("click", function () {
        applyFilter(this.getAttribute("data-photo-filter"));
      });
    }
  }

  function initPhotoLightbox() {
    var triggers = document.querySelectorAll("[data-photo-open]");
    if (!triggers.length) {
      return;
    }

    var overlay = document.createElement("div");
    overlay.className = "lightbox";
    overlay.id = "lightbox";
    overlay.setAttribute("role", "dialog");
    overlay.setAttribute("aria-modal", "true");
    overlay.setAttribute("aria-labelledby", "lightbox-title");
    overlay.hidden = true;
    overlay.innerHTML =
      '<div class="lightbox-backdrop" data-lightbox-close></div>' +
      '<div class="lightbox-panel" role="document">' +
      '<div class="lightbox-head">' +
      '<div class="lightbox-meta">' +
      '<p class="lightbox-title" id="lightbox-title"></p>' +
      '<p class="lightbox-sub"></p>' +
      "</div>" +
      '<button type="button" class="lightbox-close" data-lightbox-close aria-label="Close lightbox">×</button>' +
      "</div>" +
      '<figure class="lightbox-figure">' +
      '<img class="lightbox-image" alt="" />' +
      "</figure>" +
      '<div class="lightbox-foot">' +
      '<button type="button" class="lightbox-nav" data-lightbox-prev aria-label="Previous photo"><span class="lightbox-arrow" aria-hidden="true">⇐</span> Prev</button>' +
      '<span class="lightbox-counter" aria-live="polite"></span>' +
      '<button type="button" class="lightbox-nav" data-lightbox-next aria-label="Next photo">Next <span class="lightbox-arrow" aria-hidden="true">⇒</span></button>' +
      '<a class="lightbox-collection" href="#">View collection</a>' +
      "</div>" +
      "</div>";
    document.body.appendChild(overlay);

    var image = overlay.querySelector(".lightbox-image");
    var title = overlay.querySelector(".lightbox-title");
    var sub = overlay.querySelector(".lightbox-sub");
    var counter = overlay.querySelector(".lightbox-counter");
    var prevBtn = overlay.querySelector("[data-lightbox-prev]");
    var nextBtn = overlay.querySelector("[data-lightbox-next]");
    var collectionLink = overlay.querySelector(".lightbox-collection");
    var closeBtn = overlay.querySelector(".lightbox-close");

    var group = [];
    var index = 0;
    var lastTrigger = null;
    var touchStartX = null;
    var touchStartY = null;

    function currentPath() {
      return (
        window.location.pathname
          .replace(/\/index\.html$/, "")
          .replace(/\/+$/, "") || "/"
      );
    }

    function groupFor(trigger) {
      var gallery = trigger.getAttribute("data-gallery") || "";
      var result = [];
      for (var i = 0; i < triggers.length; i++) {
        if ((triggers[i].getAttribute("data-gallery") || "") === gallery) {
          result.push(triggers[i]);
        }
      }
      if (!result.length) {
        result = [trigger];
      }
      return result;
    }

    function show(i) {
      if (!group.length) {
        return;
      }
      index = (i + group.length) % group.length;
      var trigger = group[index];
      var tileImg = trigger.querySelector("img");
      var src = tileImg ? tileImg.getAttribute("src") : "";
      if (src) {
        image.setAttribute("src", src);
      } else {
        image.removeAttribute("src");
      }
      var collTitle = trigger.getAttribute("data-collection-title") || "";
      var collDate = trigger.getAttribute("data-collection-date") || "";
      var collLocation = trigger.getAttribute("data-collection-location") || "";
      title.textContent = collTitle;
      var subParts = [];
      if (collDate) {
        subParts.push(collDate);
      }
      if (collLocation) {
        subParts.push(collLocation);
      }
      sub.textContent = subParts.join(" · ");
      counter.textContent = index + 1 + " / " + group.length;
      var navDisabled = group.length <= 1;
      prevBtn.disabled = navDisabled;
      nextBtn.disabled = navDisabled;

      var collUrl = trigger.getAttribute("data-collection-url") || "";
      if (collUrl && collUrl.replace(/\/+$/, "") !== currentPath()) {
        collectionLink.setAttribute("href", collUrl);
        collectionLink.hidden = false;
      } else {
        collectionLink.hidden = true;
      }
    }

    function open(trigger) {
      lastTrigger = trigger;
      group = groupFor(trigger);
      var i = group.indexOf(trigger);
      overlay.hidden = false;
      document.body.classList.add("lightbox-open");
      show(i < 0 ? 0 : i);
      closeBtn.focus();
    }

    function close() {
      if (overlay.hidden) {
        return;
      }
      overlay.hidden = true;
      document.body.classList.remove("lightbox-open");
      image.removeAttribute("src");
      if (lastTrigger && lastTrigger.focus) {
        lastTrigger.focus();
      }
      lastTrigger = null;
    }

    function focusables() {
      var nodes = overlay.querySelectorAll(
        "button:not([hidden]):not([disabled]), a[href]:not([hidden])",
      );
      var list = [];
      for (var i = 0; i < nodes.length; i++) {
        if (nodes[i].getClientRects().length) {
          list.push(nodes[i]);
        }
      }
      return list;
    }

    for (var t = 0; t < triggers.length; t++) {
      triggers[t].addEventListener("click", function () {
        open(this);
      });
    }

    overlay.addEventListener("click", function (event) {
      var target = event.target;
      while (target && target !== overlay) {
        if (target.hasAttribute && target.hasAttribute("data-lightbox-close")) {
          close();
          return;
        }
        target = target.parentNode;
      }
    });

    prevBtn.addEventListener("click", function () {
      show(index - 1);
    });
    nextBtn.addEventListener("click", function () {
      show(index + 1);
    });

    document.addEventListener("keydown", function (event) {
      if (overlay.hidden) {
        return;
      }
      if (event.key === "Escape") {
        event.preventDefault();
        close();
        return;
      }
      if (event.key === "ArrowLeft") {
        event.preventDefault();
        show(index - 1);
        return;
      }
      if (event.key === "ArrowRight") {
        event.preventDefault();
        show(index + 1);
        return;
      }
      if (event.key === "Tab") {
        var list = focusables();
        if (!list.length) {
          return;
        }
        var first = list[0];
        var last = list[list.length - 1];
        var active = document.activeElement;
        if (event.shiftKey) {
          if (active === first || list.indexOf(active) === -1) {
            event.preventDefault();
            last.focus();
          }
        } else if (active === last || list.indexOf(active) === -1) {
          event.preventDefault();
          first.focus();
        }
      }
    });

    var figure = overlay.querySelector(".lightbox-figure");
    figure.addEventListener(
      "touchstart",
      function (event) {
        if (event.touches.length !== 1) {
          return;
        }
        touchStartX = event.touches[0].clientX;
        touchStartY = event.touches[0].clientY;
      },
      { passive: true },
    );
    figure.addEventListener(
      "touchend",
      function (event) {
        if (touchStartX === null) {
          return;
        }
        var touch = event.changedTouches[0];
        var dx = touch.clientX - touchStartX;
        var dy = touch.clientY - touchStartY;
        touchStartX = null;
        touchStartY = null;
        if (Math.abs(dx) > 45 && Math.abs(dx) > Math.abs(dy)) {
          show(dx < 0 ? index + 1 : index - 1);
        }
      },
      { passive: true },
    );
  }

  function init() {
    initTheme();
    highlightNav();
    initPhotoFilters();
    initPhotoLightbox();
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init);
  } else {
    init();
  }
})();
