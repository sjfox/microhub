// Model configuration tables (server/model_configs.R). Rows are plain HTML;
// ticks and buttons report to the server as input$model_config_event.
(function () {
  function send(payload) {
    if (!window.Shiny || !Shiny.setInputValue) return;
    payload.nonce = Date.now() + Math.random();
    Shiny.setInputValue("model_config_event", payload, { priority: "event" });
  }
  function contextOf(el) {
    var holder = el.closest("[data-config-context]");
    return holder ? holder.getAttribute("data-config-context") : "forecast";
  }
  document.addEventListener("change", function (e) {
    var box = e.target.closest("input[data-config-toggle]");
    if (!box) return;
    send({ type: "toggle", id: box.getAttribute("data-config-id"),
           context: box.getAttribute("data-config-toggle"), value: box.checked });
  });
  document.addEventListener("click", function (e) {
    var btn = e.target.closest("[data-config-action]");
    if (!btn || btn.disabled) return;
    e.preventDefault();
    send({ type: btn.getAttribute("data-config-action"), id: btn.getAttribute("data-config-id") || "",
           model: btn.getAttribute("data-config-model") || null, context: contextOf(btn) });
  });
})();
