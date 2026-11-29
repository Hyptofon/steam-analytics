/* Керована інтерактивність презентації (офлайн, без перехоплення клавіш Reveal.js) */
(function () {
  var lastMainIndexh = 0;
  var MAIN_SLIDE_COUNT = 16;

  function syncThemeControls(slide) {
    var rev = document.querySelector(".reveal");
    if (!rev || !slide) return;
    if (slide.classList.contains("scene-paper")) {
      rev.classList.add("has-paper-bg");
      rev.classList.remove("has-dark-bg");
    } else {
      rev.classList.add("has-dark-bg");
      rev.classList.remove("has-paper-bg");
    }
  }

  function bindContrastSwitchers() {
    var btns = document.querySelectorAll(".c-tab-btn[data-contrast-target]");
    btns.forEach(function (btn) {
      btn.addEventListener("click", function () {
        var scope = btn.closest("section");
        if (!scope) return;
        var tgt = btn.getAttribute("data-contrast-target");
        scope.querySelectorAll(".c-tab-btn[data-contrast-target]").forEach(function (b) {
          b.classList.toggle("active", b === btn);
          b.setAttribute("aria-pressed", b === btn ? "true" : "false");
        });
        scope.querySelectorAll("[data-contrast-panel]").forEach(function (p) {
          p.style.display = p.getAttribute("data-contrast-panel") === tgt ? "block" : "none";
        });
      });
    });
  }

  function bindJumpAndReturn() {
    document.querySelectorAll("[data-jump-id]").forEach(function (el) {
      el.addEventListener("click", function (ev) {
        ev.preventDefault();
        if (window.Reveal && typeof window.Reveal.getIndices === "function") {
          var idx = window.Reveal.getIndices().h;
          if (idx < MAIN_SLIDE_COUNT) lastMainIndexh = idx;
        }
        var targetId = el.getAttribute("data-jump-id");
        var sec = document.getElementById(targetId);
        if (sec && window.Reveal) {
          var indices = window.Reveal.getIndices(sec);
          window.Reveal.slide(indices.h, indices.v || 0);
        }
      });
    });

    document.querySelectorAll(".back-to-talk").forEach(function (btn) {
      btn.addEventListener("click", function (ev) {
        ev.preventDefault();
        if (window.Reveal) {
          window.Reveal.slide(lastMainIndexh, 0);
        }
      });
    });
  }

  function initRevealHooks() {
    bindContrastSwitchers();
    bindJumpAndReturn();
    if (window.Reveal && typeof window.Reveal.on === "function") {
      syncThemeControls(window.Reveal.getCurrentSlide());
      window.Reveal.on("slidechanged", function (event) {
        if (typeof event.indexh === "number" && event.indexh < MAIN_SLIDE_COUNT) {
          lastMainIndexh = event.indexh;
        }
        syncThemeControls(event.currentSlide);
      });
    } else {
      syncThemeControls(document.querySelector(".reveal .slides section"));
    }
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", initRevealHooks);
  } else {
    initRevealHooks();
  }
})();
