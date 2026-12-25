(function () {
  if (window.supposeWorldRangeRegistered) return;
  window.supposeWorldRangeRegistered = true;
  const binding = new Shiny.InputBinding();
  const values = (el) =>
    el.dataset.values ? JSON.parse(el.dataset.values) : null;
  const read = (el) => {
    const v = values(el);
    return v ? v[Number(el.value) - 1] : Number(el.value);
  };
  const show = (el) => {
    const value = read(el);
    const out = document.getElementById(el.id + "-value");
    if (out) out.textContent = String(value);
    el.setAttribute("aria-valuetext", String(value));
    if (el.dataset.rangeMin !== undefined && el.dataset.rangeMax !== undefined) {
      const lo = Number(el.dataset.rangeMin);
      const hi = Number(el.dataset.rangeMax);
      const extrap = Number.isFinite(lo) && Number.isFinite(hi) && (value < lo || value > hi);
      if (out) out.classList.toggle("is-extrapolating", extrap);
      const badge = document.getElementById(el.id + "-badge");
      if (badge) {
        badge.textContent = extrap ? "Extrapolation" : "";
        badge.classList.toggle("is-visible", extrap);
      }
    }
  };
  const set = (el, value) => {
    const v = values(el);
    el.value = v
      ? v.reduce(
          (best, x, i) =>
            Math.abs(x - value) < Math.abs(v[best] - value) ? i : best,
          0,
        ) + 1
      : value;
    show(el);
  };
  Object.assign(binding, {
    find: (scope) => $(scope).find("input.suppose-world-range"),
    getValue: read,
    setValue: set,
    initialize: show,
    subscribe: (el, callback) =>
      $(el).on("input.supposeWorldRange change.supposeWorldRange", () => {
        show(el);
        callback(false);
      }),
    unsubscribe: (el) => $(el).off(".supposeWorldRange"),
    getRatePolicy: () => ({ policy: "debounce", delay: 100 }),
    receiveMessage: (el, data) => {
      const previous = read(el);
      if (data.values !== undefined) {
        el.dataset.values = JSON.stringify(data.values);
        el.min = 1;
        el.max = data.values.length;
        el.step = 1;
      } else if (!values(el)) {
        for (const key of ["min", "max", "step"])
          if (data[key] !== undefined) el[key] = data[key];
      }
      if (data.label !== undefined)
        document.getElementById(el.id + "-label").textContent = data.label;
      for (const key of ["min", "max"])
        if (data[key] !== undefined)
          document.getElementById(el.id + "-" + key).textContent = String(
            data[key],
          );
      set(el, data.value === undefined ? previous : data.value);
      $(el).trigger("change");
    },
  });
  Shiny.inputBindings.register(binding, "suppose.worldRange");

  // Client-side stepping through saved posterior draws (no resampling).
  let timer = null;
  let activeButton = null;
  let activeTarget = null;
  const stopPlay = () => {
    if (timer) {
      clearInterval(timer);
      timer = null;
    }
    if (activeButton) {
      activeButton.setAttribute("aria-pressed", "false");
      activeButton.textContent = "Play";
      activeButton.classList.remove("is-playing");
      activeButton = null;
    }
    activeTarget = null;
  };

  document.addEventListener("click", (e) => {
    const btn = e.target.closest(".world-play-toggle");
    if (!btn) {
      if (
        activeButton &&
        (e.target.closest('[data-bs-dismiss="modal"]') ||
          e.target.closest('[id$="-previous"]') ||
          e.target.closest('[id$="-next_draw"]'))
      ) {
        stopPlay();
      }
      return;
    }
    if (activeButton === btn) {
      stopPlay();
      return;
    }
    stopPlay();
    const target = document.getElementById(btn.dataset.target);
    if (!target) return;
    activeButton = btn;
    activeTarget = target;
    btn.setAttribute("aria-pressed", "true");
    btn.textContent = "Pause";
    btn.classList.add("is-playing");
    const reduced =
      window.matchMedia &&
      window.matchMedia("(prefers-reduced-motion: reduce)").matches;
    timer = setInterval(() => {
      if (!document.body.contains(target) || !document.body.contains(btn)) {
        stopPlay();
        return;
      }
      const max = Number(target.max) || 1;
      const min = Number(target.min) || 1;
      const next = Number(target.value) >= max ? min : Number(target.value) + 1;
      target.value = String(next);
      show(target);
      $(target).trigger("change");
    }, reduced ? 1800 : 900);
  });

  document.addEventListener("pointerdown", (e) => {
    if (activeTarget && e.target === activeTarget) {
      stopPlay();
    }
  });

  document.addEventListener("keydown", (e) => {
    if (
      activeTarget &&
      e.target === activeTarget &&
      [
        "ArrowLeft",
        "ArrowRight",
        "ArrowUp",
        "ArrowDown",
        "Home",
        "End",
        "PageUp",
        "PageDown",
      ].includes(e.key)
    ) {
      stopPlay();
    }
  });

  document.addEventListener("hidden.bs.modal", () => {
    if (activeButton) stopPlay();
  });
})();
