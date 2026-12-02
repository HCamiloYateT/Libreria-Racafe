(function ($, Shiny) {
  "use strict";
  if (!Shiny || window.racafeShinyUI) return;
  window.racafeShinyUI = true;
  function expanded(el) { el.querySelector("summary").setAttribute("aria-expanded", String(el.open)); }
  var binding = new Shiny.InputBinding();
  $.extend(binding, {
    find: function (scope) { return $(scope).find("details.rsh-collapsible"); },
    getValue: function (el) { return el.open; },
    subscribe: function (el, callback) {
      expanded(el);
      el.rshToggle = function () {
        expanded(el); callback(false);
        // Shiny vuelve a medir outputs y reactiva los que estaban suspendidos al ocultarse.
        $(el).trigger(el.open ? "shown" : "hidden");
      };
      el.addEventListener("toggle", el.rshToggle);
    },
    unsubscribe: function (el) { el.removeEventListener("toggle", el.rshToggle); delete el.rshToggle; },
    receiveMessage: function (el, data) {
      if (typeof data.open === "boolean") { el.open = data.open; expanded(el); }
    }
  });
  Shiny.inputBindings.register(binding, "racafeShiny.collapsible");
}(window.jQuery, window.Shiny));

// LISTAS Y OVERLAYS ----
(function ($, Shiny) {
  "use strict";
  if (!Shiny || window.rshPresentation) return;
  window.rshPresentation = true;
  const overlays = new Map();
  function select_item(event) {
    if (!(event.target instanceof Element)) return;
    const item = event.target.closest('.rsh-list-item[data-rsh-input]');
    if (!item || item.getAttribute('aria-disabled') === 'true') return;
    if (event.type === 'keydown') {
      if (!['Enter', ' '].includes(event.key)) return;
      event.preventDefault();
    }
    const value = JSON.parse(item.dataset.rshValue), id = item.dataset.rshInput;
    document.querySelectorAll('.rsh-list-item[data-rsh-input]').forEach(function (other) {
      if (other.dataset.rshInput !== id) return;
      other.classList.toggle('rsh-list-item--selected', other === item);
      other.setAttribute('aria-pressed', String(other === item));
    });
    Shiny.setInputValue(id, value, {priority:'event'});
    item.dispatchEvent(new CustomEvent('rsh:list-select', {bubbles:true, detail:{id:id, value:value}}));
  }
  document.addEventListener('click', select_item);
  document.addEventListener('keydown', select_item);
  function overlay(id, show) {
    overlays.set(id, show);
    const host = document.getElementById(id);
    if (!host || !host.classList.contains('rsh-overlay')) return;
    host.setAttribute('aria-busy', String(show));
    host.querySelector('.rsh-overlay-cover').hidden = !show;
  }
  Shiny.addCustomMessageHandler('rsh-overlay', function (data) {
    overlay(data.id, data.show);
  });
  function triggered(id) {
    document.querySelectorAll('.rsh-overlay[data-rsh-triggers]').forEach(function (host) {
      const triggers = JSON.parse(host.dataset.rshTriggers);
      if (triggers.includes(id)) overlay(host.id, true);
    });
  }
  document.addEventListener('click', function (event) {
    if (!(event.target instanceof Element)) return;
    const button = event.target.closest('.action-button');
    if (button && !button.disabled) triggered(button.id);
  }, true);
  $(document).on('shiny:inputchanged.rshOverlay', function (event) {
    if (event.value === true || (typeof event.value === 'number' && event.value > 0)) triggered(event.name);
  });
  $(document).on('shiny:disconnected.rshOverlay', function () {
    overlays.forEach((show,id) => overlay(id,false));
    document.querySelectorAll('.rsh-overlay').forEach(host => overlay(host.id,false));
  });
  $(document).on('shiny:error.rshOverlay', function (event) {
    const host = event.target.closest && event.target.closest('.rsh-overlay');
    if (host) overlay(host.id,false);
  });
  $(function () {
    new MutationObserver(function (records) {
      if (records.some(record => Array.from(record.addedNodes).some(node => node.nodeType === 1 &&
        (node.matches('.rsh-overlay') || node.querySelector('.rsh-overlay'))))) overlays.forEach((show,id) => overlay(id,show));
    }).observe(document.body, {childList:true, subtree:true});
  });
}(window.jQuery, window.Shiny));


// Resumen horizontal por etapas ----
(function ($, Shiny) {
  "use strict";
  if (!$ || !Shiny) return;
  const selector = ".rsh-stepper[data-stepper]";
  const states = new WeakMap();
  const labels = {
    completed: "Completada", current: "Actual", pending: "Pendiente", rejected: "Rechazada", cancelled: "Cancelada"
  };
  const icons = { completed: "✓", current: "●", pending: "○", rejected: "×", cancelled: "−" };

  function node(tag, className, parent) {
    const el = document.createElement(tag);
    el.className = className;
    parent.append(el);
    return el;
  }

  function render(state, config) {
    const ids = new Set(config.steps.map(step => step.id));
    for (const [id, item] of state.items) {
      if (!ids.has(id)) {
        item.remove();
        state.items.delete(id);
      }
    }
    const connections = new Map((config.connections || []).map(link => [JSON.stringify([link.from, link.to]), link]));
    state.list.classList.toggle("rsh-stepper-linked", connections.size > 0);
    let previousStatus;
    let completed = 0;
    config.steps.forEach((step, index) => {
      let item = state.items.get(step.id);
      if (!item) {
        item = document.createElement("li");
        item.className = "rsh-stepper-step";
        state.items.set(step.id, item);
      }
      if (item !== state.list.children[index]) state.list.insertBefore(item, state.list.children[index] || null);
      const tag = config.selectable ? "BUTTON" : "DIV";
      let control = item.firstElementChild;
      if (!control || control.tagName !== tag) {
        item.replaceChildren();
        control = node(tag.toLowerCase(), "rsh-stepper-control", item);
        if (config.selectable) control.type = "button";
        node("span", "rsh-stepper-marker", control).setAttribute("aria-hidden", "true");
        node("span", "rsh-stepper-title", control);
        node("span", "rsh-stepper-description", control);
        node("span", "rsh-stepper-status", control);
      }
      const [marker, title, description, status] = control.children;
      item.dataset.stepId = step.id;
      item.dataset.status = step.status;
      item.dataset.reached = String(previousStatus === "completed" && step.status !== "pending");
      if (step.status === "current") item.setAttribute("aria-current", "step");
      else item.removeAttribute("aria-current");
      if (step.color) item.style.setProperty("--rsh-step-color", step.color);
      else item.style.removeProperty("--rsh-step-color");
      if (step.tooltip) control.title = step.tooltip;
      else control.removeAttribute("title");
      if (config.selectable) control.setAttribute("aria-pressed", String(config.selected === step.id));
      marker.textContent = step.icon || icons[step.status];
      title.textContent = step.title;
      description.textContent = step.description || "";
      description.hidden = !step.description;
      status.textContent = labels[step.status];
      const link = index && connections.get(JSON.stringify([config.steps[index - 1].id, step.id]));
      item.querySelector(".rsh-stepper-connection")?.remove();
      item.classList.toggle("rsh-stepper-has-connection", Boolean(link));
      if (link) {
        const caption = node("span", "rsh-stepper-connection", item);
        if (link.tooltip) caption.title = link.tooltip;
        item.style.setProperty("--rsh-link-color", link.color || "var(--rsh-stepper-line)");
        item.style.setProperty("--rsh-link-style", link.style === "dashed" ? "dashed" : "solid");
        for (const line of [link.title, [link.value, link.unit].filter(Boolean).join(" "), link.target,
                            link.description, link.status].filter(Boolean)) {
          node("span", "", caption).textContent = line;
        }
      }
      previousStatus = step.status;
      if (step.status === "completed") completed += 1;
    });
    const percent = config.steps.length ? Math.round(100 * completed / config.steps.length) : 0;
    state.progress.hidden = !config.showProgress && !config.showPercent;
    state.bar.hidden = !config.showProgress;
    state.bar.value = percent;
    state.percent.hidden = !config.showPercent;
    state.percent.textContent = percent + "%";
    state.scroll.tabIndex = !config.selectable && config.steps.length ? 0 : -1;
  }

  function select(state, id) {
    if (state.config.selected === id) return;
    const previous = state.items.get(state.config.selected);
    if (previous) previous.firstElementChild.setAttribute("aria-pressed", "false");
    state.config.selected = id;
    state.items.get(id).firstElementChild.setAttribute("aria-pressed", "true");
    if (state.notify) state.notify(false);
  }

  const binding = new Shiny.InputBinding();
  $.extend(binding, {
    find: scope => $(scope).find(selector),
    initialize(el) {
      if (states.has(el)) return;
      const scroll = el.firstElementChild;
      const progress = el.lastElementChild;
      const state = {
        scroll, list: scroll.firstElementChild, progress, bar: progress.firstElementChild,
        percent: progress.lastElementChild, items: new Map(), config: JSON.parse(el.dataset.stepper)
      };
      state.click = function (event) {
        const button = event.target.closest("button.rsh-stepper-control");
        if (!button || button.closest(selector) !== el || !state.config.selectable) return;
        select(state, button.parentElement.dataset.stepId);
      };
      states.set(el, state);
      render(state, state.config);
    },
    getValue: el => states.get(el).config.selected,
    subscribe(el, callback) {
      const state = states.get(el);
      state.notify = callback;
      el.addEventListener("click", state.click);
    },
    unsubscribe(el) {
      const state = states.get(el);
      state.notify = null;
      el.removeEventListener("click", state.click);
    },
    receiveMessage(el, message) {
      const state = states.get(el);
      const config = { ...state.config, ...message };
      if (config.selected !== null && !config.steps.some(step => step.id === config.selected)) {
        if (Object.prototype.hasOwnProperty.call(message, "selected")) {
          Shiny.notifications.show({ html: "La etapa seleccionada no existe en la lista.", type: "error" });
          return;
        }
        config.selected = null;
      }
      const changed = state.config.selected !== config.selected;
      const focus = document.activeElement;
      render(state, config);
      if (focus !== document.activeElement && el.contains(focus)) focus.focus({ preventScroll: true });
      state.config = config;
      if (changed && state.notify) state.notify(false);
    }
  });
  Shiny.inputBindings.register(binding, "racafeShiny.stepper");
}(window.jQuery, window.Shiny));

// Expansión de las tarjetas de una lista, conservando sus bindings nativos.
(function () {
  "use strict";
  if (window.rshItemLists) return;
  window.rshItemLists = true;
  function cards(host) {
    return Array.from(host.children).filter(card => card.matches("details.rsh-item-card"));
  }
  function refresh(host) {
    const list = host.closest(".rsh-item-list");
    const button = list?.querySelector(":scope > .rsh-item-toolbar [data-rsh-item-toggle]");
    if (!button) return;
    const all = cards(host).every(card => card.open);
    button.dataset.open = String(all);
    button.textContent = all ? "Contraer todo" : "Expandir todo";
  }
  document.addEventListener("click", function (event) {
    const segment = event.target.closest("[data-rsh-item-segment]");
    if (segment) {
      const card = document.getElementById(segment.getAttribute("aria-controls"));
      if (card) {
        card.open = !card.open;
        if (card.open) card.scrollIntoView({ block: "nearest" });
      }
      return;
    }
    const button = event.target.closest("[data-rsh-item-toggle]");
    if (!button) return;
    const host = document.getElementById(button.getAttribute("aria-controls"));
    if (!host) return;
    const items = cards(host);
    const open = !items.every(card => card.open);
    items.forEach(card => { card.open = open; });
    refresh(host);
  });
  document.addEventListener("toggle", function (event) {
    const card = event.target;
    if (!card.matches("details.rsh-item-card")) return;
    refresh(card.parentElement);
    const list = card.closest(".rsh-item-list");
    list?.querySelectorAll("[data-rsh-item-segment]").forEach(button => {
      if (button.getAttribute("aria-controls") === card.id) button.setAttribute("aria-expanded", String(card.open));
    });
  }, true);
}());
