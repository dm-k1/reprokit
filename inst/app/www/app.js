// The app's two bits of browser code: the colour scheme switch and the
// layout of each tool (inputs alone, or inputs beside results).
(function () {
  "use strict";

  // Colour scheme -----------------------------------------------------------
  // Dark by default; the button in the title bar switches to light, and the
  // choice is remembered in this browser.
  var root = document.documentElement;

  var stored = function () {
    try {
      return window.localStorage.getItem("oracle-theme");
    } catch (e) {
      return null;
    }
  };

  var applyTheme = function (theme) {
    root.setAttribute("data-bs-theme", theme);
    var button = document.getElementById("theme_toggle");
    if (button) button.setAttribute("aria-pressed", String(theme === "dark"));
  };

  // Set the scheme before the page is drawn, so it does not flash.
  applyTheme(stored() === "light" ? "light" : "dark");

  document.addEventListener("DOMContentLoaded", function () {
    applyTheme(root.getAttribute("data-bs-theme"));
  });

  document.addEventListener("click", function (event) {
    if (!event.target.closest("#theme_toggle")) return;
    var next = root.getAttribute("data-bs-theme") === "dark" ? "light" : "dark";
    applyTheme(next);
    try {
      window.localStorage.setItem("oracle-theme", next);
    } catch (e) { /* remembering is optional */ }
  });

  // Tool layout ---------------------------------------------------------------
  // The server sends list(id, results): show the results beside the inputs,
  // or the inputs alone.
  var setToolState = function (message) {
    var tool = document.getElementById(message.id);
    if (!tool) return;
    tool.classList.toggle("has-results", !!message.results);
    tool.classList.toggle("is-setup", !message.results);
    // Let Shiny and bslib redraw what just appeared or changed size.
    window.dispatchEvent(new Event("resize"));
    if (window.jQuery) window.jQuery(tool).trigger("shown");
  };

  if (window.Shiny && window.Shiny.addCustomMessageHandler) {
    window.Shiny.addCustomMessageHandler("tool-state", setToolState);
  } else {
    document.addEventListener("DOMContentLoaded", function () {
      if (window.Shiny) window.Shiny.addCustomMessageHandler("tool-state", setToolState);
    });
  }
})();
