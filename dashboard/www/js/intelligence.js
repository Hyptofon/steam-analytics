/* Функціональні мікро-інтеракції для STEAM INTELLIGENCE PLATFORM */
(function () {
  document.addEventListener("keydown", function (e) {
    if (e.key === "/" && !e.ctrlKey && !e.metaKey && !e.altKey) {
      var tag = (document.activeElement && document.activeElement.tagName) || "";
      if (tag !== "INPUT" && tag !== "TEXTAREA" && tag !== "SELECT") {
        var inp = document.getElementById("global_search_q");
        if (inp) {
          e.preventDefault();
          inp.focus();
          inp.select();
        }
      }
    }
  });
})();
