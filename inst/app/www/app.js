// Moves to the results once they are ready.
document.addEventListener("DOMContentLoaded", function () {
  Shiny.addCustomMessageHandler("show_results", function (message) {
    setTimeout(function () {
      var results = document.getElementById("results");
      if (!results) return;
      var calm = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
      results.closest(".step").scrollIntoView({ behavior: calm ? "auto" : "smooth" });
    }, 300);
  });
});
