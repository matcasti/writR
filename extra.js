// Figures drawn by the code have no text of their own: say what they are to
// screen readers, with the caption when there is one.
document.addEventListener("DOMContentLoaded", function () {
  document.querySelectorAll("main img:not(.logo)").forEach(function (img) {
    if (img.getAttribute("alt")) return;
    var box = img.closest("figure, .figure");
    var cap = box && box.querySelector("figcaption, .caption");
    var text = cap && cap.textContent.trim();
    img.setAttribute("alt", text || "Figure drawn by the code above");
  });
});
