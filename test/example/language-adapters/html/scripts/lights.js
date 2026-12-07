// The flicker: dims the lights now and then, unless the reader asks for less
// motion. A classic script, loaded with defer, so it runs once the page is
// parsed and shares no module scope.
(function flicker() {
  "use strict";
  var calm = window.matchMedia("(prefers-reduced-motion: reduce)");
  var root = document.documentElement;

  function dimSoon() {
    if (calm.matches) return;
    window.setTimeout(function () {
      root.dataset.lights = "dim";
      window.setTimeout(function () {
        delete root.dataset.lights;
        dimSoon();
      }, 120 + Math.random() * 200);
    }, 4000 + Math.random() * 8000);
  }

  dimSoon();
})();
