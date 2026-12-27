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
  // A server ends the connection of a page that is left open for a long time.
  $(document).on("shiny:disconnected", function () {
    if (document.getElementById("ended")) return;
    var note = document.createElement("p");
    note.id = "ended";
    note.className = "problem";
    note.setAttribute("role", "alert");
    note.textContent = "The connection to the app has ended. Reload the page to start again.";
    document.body.prepend(note);
  });
});
