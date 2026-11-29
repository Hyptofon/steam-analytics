/* Керована офлайн-навігація (14 основних + 8 резервних), авто-анімації слайдів і ресайз Plotly.
   Жодних жорстких індексів слайдів: структура визначається з data-slide-role в DOM. */
(function () {
  var lastMainIndexh = 0;
  var backupUnlocked = false;

  function getSlideRole(slide) {
    if (!slide) return "main";
    return slide.getAttribute("data-slide-role") ||
      (slide.id && slide.id.indexOf("sec-b") === 0 ? "backup" : "main");
  }

  function getMainSlidesCount() {
    var mains = document.querySelectorAll('.reveal .slides section[data-slide-role="main"]');
    if (mains.length > 0) return mains.length;
    var all = document.querySelectorAll(".reveal .slides section");
    var c = 0;
    all.forEach(function (s) {
      if (getSlideRole(s) === "main") c += 1;
    });
    return c || all.length;
  }

  function syncThemeAndControls(slide, indexh) {
    var rev = document.querySelector(".reveal");
    if (!rev || !slide) return;
    if (slide.classList.contains("scene-paper")) {
      rev.classList.add("has-paper-bg");
      rev.classList.remove("has-dark-bg");
    } else {
      rev.classList.add("has-dark-bg");
      rev.classList.remove("has-paper-bg");
    }
    var mainCount = getMainSlidesCount();
    var navRight = rev.querySelector(".controls .navigate-right");
    if (navRight) {
      var lockNext = getSlideRole(slide) === "main" && indexh >= mainCount - 1;
      navRight.classList.toggle("main-end-locked", lockNext);
      if (lockNext) {
        navRight.setAttribute("title", "Кінець основного виступу — оберіть слайд резерву внизу");
      } else {
        navRight.removeAttribute("title");
      }
    }
  }

  function triggerSlideAnimation(slide) {
    if (!slide) return;
    slide.classList.remove("anim-ready");
    void slide.offsetWidth;
    slide.classList.add("anim-ready");
  }

  function resizePlotlyInSlide(slide) {
    if (!slide || !window.Plotly || !window.Plotly.Plots) return;
    var plots = slide.querySelectorAll(".js-plotly-plot");
    plots.forEach(function (gd) {
      try {
        window.Plotly.Plots.resize(gd);
      } catch (e) {}
    });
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
        resizePlotlyInSlide(scope);
      });
    });
  }

  function bindJumpAndReturn() {
    document.querySelectorAll("[data-jump-id]").forEach(function (el) {
      el.addEventListener("click", function (ev) {
        ev.preventDefault();
        if (window.Reveal && typeof window.Reveal.getIndices === "function") {
          var cur = window.Reveal.getCurrentSlide();
          if (getSlideRole(cur) === "main") {
            lastMainIndexh = window.Reveal.getIndices().h;
          }
        }
        var targetId = el.getAttribute("data-jump-id");
        var sec = document.getElementById(targetId);
        if (sec && window.Reveal) {
          backupUnlocked = true;
          var indices = window.Reveal.getIndices(sec);
          window.Reveal.slide(indices.h, indices.v || 0);
        }
      });
    });

    document.querySelectorAll(".back-to-talk").forEach(function (btn) {
      btn.addEventListener("click", function (ev) {
        ev.preventDefault();
        backupUnlocked = false;
        if (window.Reveal) {
          window.Reveal.slide(lastMainIndexh, 0);
        }
      });
    });
  }

  function blockLinearStepIntoBackup() {
    // Перехоплюємо клавіші вперед (ArrowRight, Space, PageDown, KeyN) на останньому основному слайді
    document.addEventListener("keydown", function (ev) {
      if (!window.Reveal || typeof window.Reveal.getCurrentSlide !== "function") return;
      var cur = window.Reveal.getCurrentSlide();
      var idx = window.Reveal.getIndices().h;
      var mainCount = getMainSlidesCount();
      if (getSlideRole(cur) === "main" && idx >= mainCount - 1 && !backupUnlocked) {
        if (ev.code === "ArrowRight" || ev.code === "Space" || ev.code === "PageDown" || ev.code === "KeyN") {
          ev.preventDefault();
          ev.stopPropagation();
        }
      }
      if (getSlideRole(cur) === "backup" && ev.code === "Backspace") {
        ev.preventDefault();
        ev.stopPropagation();
        backupUnlocked = false;
        window.Reveal.slide(lastMainIndexh, 0);
      }
    }, true);
  }

  function initRevealHooks() {
    var rev = document.querySelector(".reveal");
    if (rev) rev.classList.add("motion-active");

    bindContrastSwitchers();
    bindJumpAndReturn();
    blockLinearStepIntoBackup();

    if (window.Reveal && typeof window.Reveal.on === "function") {
      var hashSlide = window.location.hash ? document.getElementById(window.location.hash.replace(/^#\/?/, "")) : null;
      if (hashSlide && getSlideRole(hashSlide) === "backup") {
        backupUnlocked = true;
      }

      var cur0 = window.Reveal.getCurrentSlide();
      var idx0 = window.Reveal.getIndices ? window.Reveal.getIndices().h : 0;
      syncThemeAndControls(cur0, idx0);
      triggerSlideAnimation(cur0);
      setTimeout(function () { resizePlotlyInSlide(cur0); }, 80);

      window.Reveal.on("slidechanged", function (event) {
        var slide = event.currentSlide;
        var role = getSlideRole(slide);
        if (role === "backup" && !backupUnlocked) {
          var mainLast = Math.max(0, getMainSlidesCount() - 1);
          window.Reveal.slide(mainLast, 0);
          return;
        }
        if (role === "main") {
          backupUnlocked = false;
          if (typeof event.indexh === "number") lastMainIndexh = event.indexh;
        }
        syncThemeAndControls(slide, event.indexh || 0);
        triggerSlideAnimation(slide);
        setTimeout(function () { resizePlotlyInSlide(slide); }, 60);
      });
    } else {
      var s0 = document.querySelector(".reveal .slides section");
      syncThemeAndControls(s0, 0);
      triggerSlideAnimation(s0);
    }
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", initRevealHooks);
  } else {
    initRevealHooks();
  }
})();
