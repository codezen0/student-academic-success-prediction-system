// =============================
// JS HANDLERS FOR SHINY LOGIN UI
// =============================

// forward user toggle clicks to Shiny
document.addEventListener('click', function(e){
  if(e.target && e.target.classList.contains('btn-act')){
    var id = e.target.getAttribute('data-id');
    Shiny.setInputValue('toggle_user', { user_id: id }, {priority: "event"});
  }
});



// Password Show / Hide Toggle
Shiny.addCustomMessageHandler("togglePwd", function(params) {
  try {
    let el = document.getElementById(params.id);
    if (el) {
      el.type = params.show ? "text" : "password";
    }
  } catch (e) {
    console.error("togglePwd error:", e);
  }
});

// Sidebar Navigation (if used)
Shiny.addCustomMessageHandler("navTo", function(params) {
  if (!params || !params.tab) return;

  const link = document.querySelector(
    '.sidebar-menu a[data-value="' + params.tab + '"]'
  );
  if (link) link.click();
});
