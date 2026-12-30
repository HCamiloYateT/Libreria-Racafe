(function ($) {
  "use strict";
  if (window.racafeShinyLoaders) return;
  window.racafeShinyLoaders = true;
  var host, active = false, mounted = false, startupDone = false, busy = false;
  function configs() { return Array.from(document.querySelectorAll(".rsh-loader-config")); }
  function first(flag) { return configs().find(function (config) { return config.dataset[flag] === "true"; }); }
  function otherWaiters() {
    return Array.from(document.querySelectorAll(".waiter-overlay")).filter(function (overlay) {
      var style = window.getComputedStyle(overlay);
      return !overlay.closest(".rsh-loader-host") && !overlay.hidden &&
        style.display !== "none" && style.visibility !== "hidden" && overlay.getClientRects().length > 0;
    });
  }
  // Un reloj por tarjeta visible. El navegador continúa mientras R está ocupado.
  var clocks = new Map();
  function syncClocks() {
    clocks.forEach(function (id, node) {
      if (!node.isConnected || !node.getClientRects().length) {
        window.clearInterval(id);
        clocks.delete(node);
      }
    });
    document.querySelectorAll(".rsh-animado .rsh-tiempo span").forEach(function (node) {
      if (clocks.has(node) || !node.getClientRects().length) return;
      var start = performance.now();
      function tick() {
        var seconds = Math.floor((performance.now() - start) / 1000);
        var minutes = Math.floor(seconds / 60);
        node.firstChild.data = String(minutes).padStart(2, "0") + ":" + String(seconds % 60).padStart(2, "0");
      }
      tick();
      clocks.set(node, window.setInterval(tick, 1000));
    });
  }
  function reconcile() {
    syncClocks();
    var seen = new Map();
    otherWaiters().forEach(function (overlay) {
      if (!overlay.querySelector(".rsh-loader-card")) return;
      var previous = seen.get(overlay.parentElement);
      if (previous) previous.remove();
      seen.set(overlay.parentElement, overlay);
    });
    // Al cerrar su preloader, bs4Dash puede retirar también esta tarjeta con R aún ocupado: se vuelve a mostrar.
    if (active && mounted && !host.querySelector(".waiter-overlay")) active = false;
    if (otherWaiters().length) hide();
    else if (busy) show(first("busy"), "calculando");
  }
  function show(config, type) {
    if (!config || !window.waiter || otherWaiters().length) return;
    if (!host) {
      host = document.createElement("div"); host.id = "rsh-loader-host";
      host.className = "rsh-loader-host"; host.hidden = true; document.body.appendChild(host);
    }
    if (active) return;
    var template = config.querySelector('template[data-rsh-type="' + type + '"]');
    if (!template) return;
    host.querySelectorAll(".waiter-overlay").forEach(function (overlay) { overlay.remove(); });
    host.hidden = false; host.setAttribute("aria-busy", "true"); active = true;
    window.waiter.show({ id: host.id, html: template.innerHTML, color: "rgba(255,255,255,0.65)",
      hideOnRender: false, hideOnError: false, hideOnSilentError: false, fadeOut: false });
    mounted = Boolean(host.querySelector(".waiter-overlay"));
  }
  function hide() {
    if (!host || !active) return;
    active = false; host.hidden = true; host.setAttribute("aria-busy", "false");
    window.waiter.hide(host.id);
  }
  // Captura el clic antes de que el binding de Shiny envíe la acción al servidor.
  document.addEventListener("click", function (event) {
    var target = event.target.closest && event.target.closest("[id]");
    if (!target) return;
    configs().some(function (config) {
      return Array.from(config.querySelectorAll("[data-rsh-trigger]")).some(function (trigger) {
        var button = document.getElementById(trigger.dataset.rshTrigger);
        if (!button || !button.contains(event.target) || button.disabled ||
            button.getAttribute("aria-disabled") === "true") return false;
        show(config, trigger.dataset.rshType); return true;
      });
    });
  }, true);
  // Activación temprana optativa, confirmada por el ciclo busy/idle del servidor.
  var inputSequence = 0, inputValues = Object.create(null);
  $(document).on("shiny:inputchanged.rshLoaders", function (event) {
    var el = event.el || document.getElementById(event.name.split(":")[0]);
    if (!el || !window.Shiny || !Shiny.shinyapp || !Shiny.shinyapp.isConnected()) return;
    var config = configs().find(function (item) {
      return item.dataset.inputScope && el.closest(item.dataset.inputScope);
    });
    if (!config || !config.dataset.confirmInput) return;
    var signature = JSON.stringify(event.value);
    if (Object.prototype.hasOwnProperty.call(inputValues, event.name) &&
        inputValues[event.name] === signature) return;
    inputValues[event.name] = signature;
    show(config, "calculando");
    Shiny.setInputValue(config.dataset.confirmInput, ++inputSequence, {priority: "deferred"});
  });
  $(document).on("shiny:busy.rshLoaders", function () { busy = true; show(first("busy"), "calculando"); });
  $(document).on("shiny:idle.rshLoaders", function () { busy = false; startupDone = true; hide(); });
  $(document).on("shiny:disconnected.rshLoaders shiny:connectionfailed.rshLoaders", function () {
    busy = false;
    hide();
    otherWaiters().forEach(function (overlay) {
      if (overlay.querySelector(".rsh-loader-card")) overlay.remove();
    });
  });
  // Una imagen personalizada fallida vuelve al recurso corporativo, sin bloquear la operación.
  document.addEventListener("error", function (event) {
    var image = event.target;
    if (!image.matches || !image.matches(".rsh-loader-logo")) return;
    var fallback = image.dataset.rshFallback;
    if (fallback && image.getAttribute("src") !== fallback && !image.dataset.rshTriedFallback) {
      image.dataset.rshTriedFallback = "true"; image.src = fallback;
    } else image.hidden = true;
  }, true);
  $(function () {
    new MutationObserver(reconcile).observe(document.body, {
      childList: true, subtree: true, attributes: true, attributeFilter: ["style", "class", "hidden"]
    });
    syncClocks();
    busy = busy || document.documentElement.classList.contains("shiny-busy");
    if (busy) reconcile();
    else if (!startupDone) show(first("startup"), "inicio");
  });
}(window.jQuery));

