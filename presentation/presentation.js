/* Керована офлайн-навігація (14 основних + 8 резервних), синхронізація фону, нумерація 1/14 vs B01–B08 і стабільний ресайз Plotly.
   Жодних жорстких індексів слайдів: структура визначається з data-slide-role у DOM. */
(function () {
  var lastMainIndexh = 0;
  var backupUnlocked = false;
  var resizeRaf = 0;
  var chartObserver = null;

  var SCENE_CLASSES = [
    "scene-dark", "scene-paper", "scene-hero-grid",
    "scene-bg-data", "scene-bg-method", "scene-bg-results",
    "scene-final-echo", "layout-backup"
  ];

  function getSlideRole(slide) {
    if (!slide) return "main";
    return slide.getAttribute("data-slide-role") ||
      (slide.id && slide.id.indexOf("sec-b") === 0 ? "backup" : "main");
  }

  function getMainSlides() {
    var mains = Array.prototype.slice.call(
      document.querySelectorAll('.reveal .slides section[data-slide-role="main"]')
    );
    if (mains.length > 0) return mains;
    return Array.prototype.slice.call(document.querySelectorAll(".reveal .slides section"));
  }

  function getBackupSlides() {
    return Array.prototype.slice.call(
      document.querySelectorAll('.reveal .slides section[data-slide-role="backup"]')
    );
  }

  function syncAllBackgroundClasses() {
    var sections = document.querySelectorAll(".reveal .slides > section");
    var bgs = document.querySelectorAll(".reveal > .backgrounds > .slide-background");
    if (!sections.length || sections.length !== bgs.length) return;
    for (var i = 0; i < sections.length; i += 1) {
      var sec = sections[i];
      var bg = bgs[i];
      SCENE_CLASSES.forEach(function (cls) {
        if (sec.classList.contains(cls)) {
          bg.classList.add(cls);
        } else {
          bg.classList.remove(cls);
        }
      });
    }
  }

  var slideNumObserver = null;
  var updatingSlideNum = false;

  function computeSlideNumberLabel(slide) {
    if (!slide) return "";
    var role = getSlideRole(slide);
    if (role === "backup") {
      var baks = getBackupSlides();
      var bIdx = baks.indexOf(slide);
      var bNum = bIdx >= 0 ? bIdx + 1 : 1;
      var bPad = bNum < 10 ? "0" + bNum : String(bNum);
      var bTot = baks.length < 10 ? "0" + baks.length : String(baks.length);
      return "B" + bPad + " / " + bTot;
    }
    var mains = getMainSlides();
    var mIdx = mains.indexOf(slide);
    var mNum = mIdx >= 0 ? mIdx + 1 : 1;
    return mNum + " / " + mains.length;
  }

  function updateSlideNumberBadge(slide) {
    var numEl = document.querySelector(".reveal .slide-number");
    var active = slide || (window.Reveal && window.Reveal.getCurrentSlide ? window.Reveal.getCurrentSlide() : null);
    if (!numEl || !active) return;
    var expected = computeSlideNumberLabel(active);
    if (expected && numEl.textContent !== expected) {
      updatingSlideNum = true;
      numEl.textContent = expected;
      updatingSlideNum = false;
    }
  }

  function attachSlideNumberObserver() {
    var numEl = document.querySelector(".reveal .slide-number");
    if (!numEl || typeof window.MutationObserver !== "function" || slideNumObserver) return;
    slideNumObserver = new window.MutationObserver(function () {
      if (updatingSlideNum) return;
      updateSlideNumberBadge(null);
    });
    slideNumObserver.observe(numEl, { childList: true, characterData: true, subtree: true });
    updateSlideNumberBadge(null);
  }

  function syncThemeAndControls(slide, indexh) {
    var rev = document.querySelector(".reveal");
    if (!rev || !slide) return;
    syncAllBackgroundClasses();
    if (slide.classList.contains("scene-paper")) {
      rev.classList.add("has-paper-bg");
      rev.classList.remove("has-dark-bg");
    } else {
      rev.classList.add("has-dark-bg");
      rev.classList.remove("has-paper-bg");
    }
    var mainCount = getMainSlides().length;
    var navRight = rev.querySelector(".controls .navigate-right");
    if (navRight) {
      var lockNext = getSlideRole(slide) === "main" && indexh >= mainCount - 1;
      navRight.classList.toggle("main-end-locked", lockNext);
      if (lockNext) {
        navRight.setAttribute("title", "Кінець основного виступу — відкрийте меню резерву");
      } else {
        navRight.removeAttribute("title");
      }
    }
    updateSlideNumberBadge(slide);
  }

  function triggerSlideAnimation(slide) {
    if (!slide) return;
    slide.classList.remove("anim-ready");
    void slide.offsetWidth;
    slide.classList.add("anim-ready");
  }

  function resizePlotlyInSlide(slide, force) {
    if (!slide || !window.Plotly || !window.Plotly.Plots) return;
    var plots = slide.querySelectorAll(".js-plotly-plot");
    plots.forEach(function (gd) {
      if (gd.offsetParent === null) return;
      var host = gd.closest("[data-contrast-panel]") || gd.closest(".chart-frame") || gd.closest(".chart-wide") || gd.parentElement;
      if (!host) return;
      // Критично: clientWidth повертає нескейлену ширину у системі 1280x720, без подвійного масштабування transform scale() на 1920x1080
      var targetW = Math.floor(host.clientWidth);
      if (!targetW || targetW < 80) return;

      var prevW = Number(gd.dataset.lastSizedWidth || "0");
      if (!force && Math.abs(targetW - prevW) <= 2) return;

      try {
        gd.style.width = "100%";
        gd.style.maxWidth = "100%";
        var svg = gd.querySelector("svg.main-svg");
        var curSvgAttrW = svg ? parseInt(svg.getAttribute("width") || "0", 10) : 0;
        if (force || Math.abs(targetW - curSvgAttrW) > 2 || Math.abs(targetW - prevW) > 2) {
          gd.dataset.lastSizedWidth = String(targetW);
          if (typeof window.Plotly.relayout === "function") {
            window.Plotly.relayout(gd, { width: targetW, autosize: false });
          } else {
            window.Plotly.Plots.resize(gd);
          }
        }
      } catch (e) {}
    });
  }

  function schedulePlotlyResize(slide, force) {
    if (resizeRaf) window.cancelAnimationFrame(resizeRaf);
    resizeRaf = window.requestAnimationFrame(function () {
      resizeRaf = 0;
      resizePlotlyInSlide(slide, force);
    });
  }

  function setupChartResizeObserver() {
    if (typeof window.ResizeObserver !== "function") return;
    chartObserver = new window.ResizeObserver(function (entries) {
      if (!window.Reveal || typeof window.Reveal.getCurrentSlide !== "function") return;
      var cur = window.Reveal.getCurrentSlide();
      if (!cur) return;
      var hit = entries.some(function (en) { return cur.contains(en.target); });
      if (hit) schedulePlotlyResize(cur, false);
    });
    document.querySelectorAll(".chart-frame, .chart-wide").forEach(function (el) {
      chartObserver.observe(el);
    });
  }

  function closeReserveMenus() {
    document.querySelectorAll(".reserve-menu.open").forEach(function (m) {
      m.classList.remove("open");
    });
    document.querySelectorAll(".reserve-toggle-btn").forEach(function (b) {
      b.setAttribute("aria-expanded", "false");
    });
  }

  function bindReserveMenu() {
    document.querySelectorAll(".reserve-toggle-btn").forEach(function (btn) {
      btn.addEventListener("click", function (ev) {
        ev.preventDefault();
        ev.stopPropagation();
        var wrap = btn.closest(".reserve-launcher");
        var menu = wrap ? wrap.querySelector(".reserve-menu") : null;
        if (!menu) return;
        var next = !menu.classList.contains("open");
        closeReserveMenus();
        if (next) {
          menu.classList.add("open");
          btn.setAttribute("aria-expanded", "true");
        }
      });
    });
    document.addEventListener("click", function (ev) {
      if (!ev.target.closest(".reserve-launcher")) {
        closeReserveMenus();
      }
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
        schedulePlotlyResize(scope, true);
      });
    });
  }

  function bindJumpAndReturn() {
    document.querySelectorAll("[data-jump-id]").forEach(function (el) {
      el.addEventListener("click", function (ev) {
        ev.preventDefault();
        closeReserveMenus();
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
    document.addEventListener("keydown", function (ev) {
      if (!window.Reveal || typeof window.Reveal.getCurrentSlide !== "function") return;
      var cur = window.Reveal.getCurrentSlide();
      var idx = window.Reveal.getIndices().h;
      var mainCount = getMainSlides().length;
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

    bindReserveMenu();
    bindContrastSwitchers();
    bindJumpAndReturn();
    blockLinearStepIntoBackup();
    setupChartResizeObserver();

    window.addEventListener("resize", function () {
      if (window.Reveal && typeof window.Reveal.getCurrentSlide === "function") {
        schedulePlotlyResize(window.Reveal.getCurrentSlide(), true);
      }
    });

    if (window.Reveal && typeof window.Reveal.on === "function") {
      var hashSlide = window.location.hash ? document.getElementById(window.location.hash.replace(/^#\/?/, "")) : null;
      if (hashSlide && getSlideRole(hashSlide) === "backup") {
        backupUnlocked = true;
      }

      var applyCurrent = function (slide, idx) {
        attachSlideNumberObserver();
        syncThemeAndControls(slide, idx);
        triggerSlideAnimation(slide);
        schedulePlotlyResize(slide, true);
      };

      window.addEventListener("hashchange", function () {
        setTimeout(function () { updateSlideNumberBadge(null); }, 20);
      });

      window.Reveal.on("ready", function (event) {
        var s = event.currentSlide || window.Reveal.getCurrentSlide();
        var h = typeof event.indexh === "number" ? event.indexh : 0;
        applyCurrent(s, h);
      });

      window.Reveal.on("slidechanged", function (event) {
        closeReserveMenus();
        var slide = event.currentSlide;
        var role = getSlideRole(slide);
        if (role === "backup" && !backupUnlocked) {
          var mainLast = Math.max(0, getMainSlides().length - 1);
          window.Reveal.slide(mainLast, 0);
          return;
        }
        if (role === "main") {
          backupUnlocked = false;
          if (typeof event.indexh === "number") lastMainIndexh = event.indexh;
        }
        applyCurrent(slide, event.indexh || 0);
      });

      window.Reveal.on("slidetransitionend", function (event) {
        var slide = event.currentSlide || window.Reveal.getCurrentSlide();
        updateSlideNumberBadge(slide);
        schedulePlotlyResize(slide, true);
      });

      if (window.Reveal.isReady && window.Reveal.isReady()) {
        var cur0 = window.Reveal.getCurrentSlide();
        var idx0 = window.Reveal.getIndices ? window.Reveal.getIndices().h : 0;
        applyCurrent(cur0, idx0);
      }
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
