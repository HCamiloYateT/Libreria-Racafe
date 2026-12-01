(function ($, Shiny) {
  "use strict";
  if (!$ || !Shiny) return;
  const host = ".racafe-timeline";
  const states = new WeakMap();
  const render = Shiny.renderContentAsync || Shiny.renderContent;
  const own = (object, key) => Object.prototype.hasOwnProperty.call(object, key);
  const rows = state => Array.from(state.list.children).filter(el => el.matches(".racafe-timeline-item"));
  const toggles = item => item.dataset.toggle === "true";
  const enabled = item => toggles(item) && item.dataset.disabled !== "true";
  const opened = item => item.dataset.open === "true";
  const eventId = item => item.dataset.eventId;
  const cardPart = (item, name) => item.querySelector(":scope > .racafe-timeline-card > .racafe-timeline-" + name);
  const timers = new WeakMap();
  const motion = matchMedia("(prefers-reduced-motion: reduce)");
  const duration = state => motion.matches ? 0 : state.duration;

  function publish(state, action, lastEvent = null) {
    state.value = {
      expanded: rows(state).filter(item => toggles(item) && opened(item)).map(eventId),
      order: state.config.order, lastEvent, lastAction: action, timestamp: Date.now()
    };
    if (state.notify) state.notify(false);
  }

  function setOpen(state, item, open, immediate = false) {
    if (!toggles(item)) return false;
    const body = cardPart(item, "item-body");
    if (!body || opened(item) === open) return false;
    const button = cardPart(item, "item-header").querySelector(".racafe-timeline-toggle");
    clearTimeout(timers.get(body));
    if (!open && body.contains(document.activeElement) && button) button.focus();
    const delay = immediate ? 0 : duration(state);
    if (open && body.hidden) {
      body.hidden = false;
      if (delay) body.getBoundingClientRect();
    }
    body.inert = !open;
    body.setAttribute("aria-hidden", String(!open));
    item.dataset.open = String(open);
    if (button) button.setAttribute("aria-expanded", String(open));
    function finish() {
      body.hidden = !open;
      if (body.isConnected) $(body).trigger(open ? "shown" : "hidden");
    }
    if (delay) timers.set(body, setTimeout(finish, delay + 20));
    else finish();
    if (open && delay) $(body).trigger("shown");
    return true;
  }

  function revealTogether(state, items) {
    // Una sola medición establece la posición inicial para todas las transiciones de apertura.
    if (!duration(state) || !items.length) return;
    items.forEach(item => { cardPart(item, "item-body").hidden = false; });
    state.list.getBoundingClientRect();
  }

  function updateControls(state) {
    const all = rows(state);
    const eligible = all.filter(enabled);
    const everyOpen = eligible.length > 0 && eligible.every(opened);
    const canCollapse = eligible.some(opened);
    const count = state.root.querySelector(":scope > .racafe-timeline-header .racafe-timeline-count");
    if (count) {
      count.hidden = !state.config.showCount;
      const label = all.length === 1 ? "1 evento registrado" : all.length + " eventos registrados";
      if (count.textContent !== label) count.textContent = label;
    }
    if (state.expandButton) {
      const collapse = state.config.accordion || everyOpen;
      state.expandButton.hidden = !state.config.showExpandAll || !eligible.length ||
        (state.config.accordion && !canCollapse);
      labelButton(state.expandButton, collapse ? "Contraer todo" : "Expandir todo", collapse ? "⇈" : "⇊");
    }
    if (state.orderButton) {
      state.orderButton.hidden = !state.config.showOrder || !all.length;
      const asc = state.config.order === "asc";
      labelButton(state.orderButton, asc ? "Ordenar del más reciente al más antiguo" :
        "Ordenar del más antiguo al más reciente", asc ? "↑" : "↓");
    }
    state.list.hidden = !all.length;
    state.empty.hidden = all.length > 0;
    all.forEach((item, index) => {
      item.dataset.markerStyle ||= state.root.dataset.markerStyle;
      const number = item.querySelector(":scope > .racafe-timeline-rail .racafe-timeline-marker-number");
      if (number && number.textContent !== String(index + 1)) number.textContent = index + 1;
    });
  }

  function labelButton(button, label, icon) {
    button.title = label;
    button.setAttribute("aria-label", label);
    if (button.firstElementChild.textContent !== icon) button.firstElementChild.textContent = icon;
  }

  function sortRows(state) {
    const { list, config } = state;
    const items = rows(state);
    items.sort((a, b) => {
      const original = Number(a.dataset.originalPosition) - Number(b.dataset.originalPosition);
      if (config.order === "none") return original;
      if (a.dataset.eventDate === undefined) return b.dataset.eventDate === undefined ? original : 1;
      if (b.dataset.eventDate === undefined) return -1;
      const delta = Number(a.dataset.eventDate) - Number(b.dataset.eventDate);
      return (config.order === "asc" ? delta : -delta) || original;
    });
    const focus = document.activeElement;
    items.forEach((item, index) => {
      if (item === list.children[index]) return;
      if (list.moveBefore) list.moveBefore(item, list.children[index] || null);
      else list.insertBefore(item, list.children[index] || null);
    });
    if (focus !== document.activeElement && list.contains(focus)) focus.focus({ preventScroll: true });
  }

  function handleClick(state, event) {
    if (!(event.target instanceof Element) || event.target.closest(host) !== state.root || event.defaultPrevented) return;
    const control = event.target.closest("[data-timeline-action]");
    if (control && control === state.orderButton) {
      state.config.order = state.config.order === "asc" ? "desc" : "asc";
      sortRows(state);
      updateControls(state);
      publish(state, "change_order");
    } else if (control && control === state.expandButton) {
      const eligible = rows(state).filter(enabled);
      const close = state.config.accordion || eligible.every(opened);
      if (!close) revealTogether(state, eligible.filter(item => !opened(item)));
      const changed = eligible.map(item => setOpen(state, item, !close)).some(Boolean);
      if (changed) {
        updateControls(state);
        publish(state, close ? "collapse_all" : "expand_all");
      }
    } else {
      const header = event.target.closest(".racafe-timeline-item-header");
      if (!header) return;
      const interactive = event.target.closest("a,button,input,select,textarea,label,summary,[role=button]," +
        "[role=link],[tabindex],[contenteditable],audio,video");
      if (interactive && !interactive.matches(".racafe-timeline-toggle")) return;
      const item = header.closest(".racafe-timeline-item");
      if (!item || !enabled(item)) return;
      const open = !opened(item);
      if (open && state.config.accordion) {
        const previous = rows(state).find(candidate => toggles(candidate) && opened(candidate));
        if (previous && !enabled(previous)) return;
        if (previous) setOpen(state, previous, false);
      }
      setOpen(state, item, open);
      updateControls(state);
      publish(state, open ? "expand" : "collapse", eventId(item));
    }
  }

  function chooseExpansion(items, rule, override) {
    const eligible = items.filter(item => (override ? enabled(item) : toggles(item)) &&
      (override || item.dataset.initial !== "false") &&
      (enabled(item) || item.dataset.initial === "true"));
    switch (rule.mode) {
      case "all": return new Set(eligible.map(eventId));
      case "first": return new Set(eligible.slice(0, 1).map(eventId));
      case "last": return new Set(eligible.slice(-1).map(eventId));
      case "ids": return new Set(rule.ids);
      default: return new Set();
    }
  }

  function validateUpdate(before, data) {
    const known = new Set(before.map(eventId));
    const ids = data.ids || [];
    if (data.action === "replace") known.clear();
    for (const id of ids) {
      if (data.action === "add" && known.has(id)) throw new Error("El evento «" + id + "» ya existe.");
      if (["remove", "update"].includes(data.action) && !known.has(id)) {
        throw new Error("El evento «" + id + "» no existe.");
      }
      if (data.action === "remove") known.delete(id);
      else known.add(id);
    }
    if (data.expand && data.expand.mode === "ids") {
      for (const id of data.expand.ids) {
        if (!known.has(id)) throw new Error("expand referencia el evento inexistente «" + id + "».");
      }
    }
  }

  async function update(state, data) {
    if (!state.root.isConnected) return;
    if (data.content && Shiny.renderDependenciesAsync) await Shiny.renderDependenciesAsync(data.content.deps);
    if (!state.root.isConnected) return;
    const before = rows(state);
    validateUpdate(before, data);
    const old = new Map(before.map(item => [eventId(item), {
      position: Number(item.dataset.originalPosition), open: opened(item) && toggles(item)
    }]));
    const remove = new Set(data.ids);
    const previousConfig = JSON.stringify(state.config);
    let changed = false;
    if (data.action) {
      before.forEach(item => {
        if (data.action === "replace" || (data.action !== "add" && remove.has(eventId(item)))) {
          Shiny.unbindAll(item);
          item.remove();
          changed = true;
        }
      });
      if (data.content && data.ids.length) {
        // Se enlazan únicamente las filas entrantes y se trasladan sin perder sus bindings.
        const staging = document.createElement("ol");
        staging.hidden = true;
        state.list.after(staging);
        try {
          await render(staging, data.content);
          if (!state.root.isConnected) return;
          let position = before.reduce((max, item) => Math.max(max, Number(item.dataset.originalPosition)), 0);
          Array.from(staging.children).filter(item => item.matches(".racafe-timeline-item")).forEach((item, index) => {
            const previous = old.get(eventId(item));
            item.dataset.originalPosition = data.action === "replace" ? index + 1 :
              previous ? previous.position : ++position;
            state.list.append(item);
            changed = true;
          });
        } finally {
          Shiny.unbindAll(staging);
          staging.remove();
        }
      }
    }
    ["title", "subtitle"].forEach(name => {
      if (!own(data, name)) return;
      const el = state.root.querySelector(":scope > .racafe-timeline-header .racafe-timeline-" + name);
      const text = data[name].value;
      if (!el || (el.hidden === (text == null) && el.textContent === (text ?? ""))) return;
      el.textContent = text ?? "";
      el.hidden = text == null;
      changed = true;
    });
    ["order", "accordion", "showCount", "showExpandAll", "showOrder", "expand"].forEach(name => {
      if (own(data, name)) state.config[name] = data[name];
    });
    // Los IDs de la configuración inicial dejan de aplicar cuando se eliminan sus eventos.
    if (state.config.expand.mode === "ids") {
      const current = new Set(rows(state).map(eventId));
      state.config.expand.ids = state.config.expand.ids.filter(id => current.has(id));
    }
    sortRows(state);
    const all = rows(state);
    const selection = chooseExpansion(all, state.config.expand, Boolean(data.expand));
    const previousNodes = new Set(before);
    const desired = new Set(all.filter(item => {
      if (!toggles(item)) return false;
      const id = eventId(item);
      if (data.expand) return selection.has(id);
      if (data.preserveState && old.has(id)) return previousNodes.has(item) ? opened(item) : old.get(id).open;
      return item.dataset.initial === undefined ? enabled(item) && selection.has(id) : item.dataset.initial === "true";
    }));
    if (state.config.accordion && desired.size > 1) {
      let first = desired.values().next().value;
      if (!data.expand && data.preserveState && previousConfig === JSON.stringify(state.config)) {
        first = all.find(item => desired.has(item) && old.get(eventId(item))?.open) || first;
      }
      desired.clear();
      desired.add(first);
      console.warn("racafeTimeline (" + state.root.id + "): accordion admite un solo evento abierto.");
    }
    revealTogether(state, all.filter(item => previousNodes.has(item) && desired.has(item) && !opened(item)));
    all.forEach(item => {
      if (setOpen(state, item, desired.has(item), !previousNodes.has(item))) changed = true;
    });
    if (data.content && data.ids.length) $(state.list).trigger("shown");
    updateControls(state);
    if (changed || previousConfig !== JSON.stringify(state.config)) publish(state, "update");
  }

  const binding = new Shiny.InputBinding();
  $.extend(binding, {
    find: scope => $(scope).find(host + "[data-config]"),
    initialize(root) {
      if (states.has(root)) return;
      const state = {
        root, config: JSON.parse(root.dataset.config), duration: Number(root.dataset.duration),
        list: root.querySelector(":scope > .racafe-timeline-scroll > .racafe-timeline-list"),
        empty: root.querySelector(":scope > .racafe-timeline-scroll > .racafe-timeline-empty"),
        expandButton: root.querySelector(":scope > .racafe-timeline-header [data-timeline-action=expand]"),
        orderButton: root.querySelector(":scope > .racafe-timeline-header [data-timeline-action=order]"),
        pending: Promise.resolve()
      };
      state.click = event => handleClick(state, event);
      states.set(root, state);
      rows(state).forEach(item => {
        const body = cardPart(item, "item-body");
        if (body) body.hidden = !opened(item);
      });
      updateControls(state);
      publish(state, "init");
    },
    getValue: root => states.get(root).value,
    subscribe(root, callback) {
      const state = states.get(root);
      state.notify = callback;
      root.addEventListener("click", state.click);
    },
    unsubscribe(root) {
      const state = states.get(root);
      if (!state) return;
      state.notify = null;
      root.removeEventListener("click", state.click);
    },
    receiveMessage(root, data) {
      const state = states.get(root);
      state.pending = state.pending.then(() => update(state, data)).catch(error => {
        const message = "racafeTimeline (" + root.id + "): " + error.message;
        console.error(message);
        if (root.isConnected) Shiny.notifications.show({ html: $("<div>").text(message).html(), type: "error" });
      });
    }
  });
  Shiny.inputBindings.register(binding, "racafeShiny.timeline");
}(window.jQuery, window.Shiny));
