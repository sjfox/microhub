// Test model performance > Open a saved comparison > Choose folder.
// Shiny uploads only each file's name, so the paths inside the chosen folder
// (which keep a comparison's per-dataset subfolders) are sent separately, in
// the same order, as input$retrospective_folder_paths. The capture listener
// runs before Shiny starts the upload, so the paths arrive first.
document.addEventListener("change", function (e) {
  var input = e.target;
  if (!input || input.id !== "retrospective_folder" || !window.Shiny || !Shiny.setInputValue) return;
  var paths = Array.prototype.map.call(input.files || [], function (f) {
    return f.webkitRelativePath || f.name;
  });
  Shiny.setInputValue("retrospective_folder_paths", paths, { priority: "event" });
}, true);
