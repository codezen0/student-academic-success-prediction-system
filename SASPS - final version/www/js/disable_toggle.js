// disable-toggle.js
document.addEventListener("DOMContentLoaded", function () {
  const toggle = document.querySelector(".sidebar-toggle");
  if (toggle) {
    toggle.style.display = "none";
    toggle.onclick = function(e) {
      e.stopPropagation();
      e.preventDefault();
      return false;
    };
  }
});
