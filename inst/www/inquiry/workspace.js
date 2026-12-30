// Keep chat, file downloads and the record drawer bound to the same session.
$(document).one("shiny:connected", function () {
  const root = document.getElementById("study-workspace");
  if (!root) return;
  const record = document.getElementById("toggle_record");
  const home = record.parentElement;
  const open = document.getElementById("study-open");
  const background = [];
  const event = (name, value) =>
    Shiny.setInputValue("study-" + name, value, { priority: "event" });
  function close() {
    if (root.hidden) return;
    event("closed", true);
    home.append(record);
    root.hidden = true;
    background.splice(0).forEach(node => { node.inert = false; });
    open.focus();
    $(window).trigger("resize");
  }
  record.addEventListener("click", close);
  root.addEventListener("click", function (e) {
    const el = e.target.closest("[data-study]");
    if (!el) return;
    const {study: action, key, value} = el.dataset;
    if (action === "close") return close();
    if (["history", "select-history", "more-history"].includes(action)) {
      const panel = root.querySelector("#study-history");
      panel.setAttribute("aria-busy", "true");
      $(document).one("shiny:idle", function () {
        panel.removeAttribute("aria-busy");
        if (action !== "more-history") root.scrollTop = 0;
      });
    }
    event("action", {action, key, value});
  });
  // Restore keyboard focus after Shiny replaces a choice or its review form.
  let target;
  root.addEventListener("focusin", e => {
    const control = e.target.closest("[data-study]");
    target = control ? control.dataset : null;
  });
  $(root).on("shiny:value", function (e) {
    if (root.hidden) return;
    requestAnimationFrame(function () {
      if (root.hidden || !target || document.activeElement !== document.body) return;
      const focus = { review: "[data-page]:not([hidden]) textarea", cancel: '[data-study="review"]',
        edit: '[data-study="threshold"]', compare: '[data-study="compare"]' };
      const item = focus[target.study] ? root.querySelector(focus[target.study]) :
        Array.from(root.querySelectorAll("[data-study]")).find(el =>
          el.offsetWidth && el.dataset.study === target.study && el.dataset.value === target.value);
      if (item) item.focus({ preventScroll: item.tagName !== "TEXTAREA" });
    });
  });
  Shiny.addCustomMessageHandler("suppose-study", function (page) {
    if (page === "close") return close();
    if (root.hidden) {
      root.hidden = false;
      root.querySelector("#study-record_slot").append(record);
      for (const el of root.parentElement.children) {
        if (el !== root && !el.inert && el.contains(open)) {
          el.inert = true;
          background.push(el);
        }
      }
    }
    root.querySelectorAll("[data-page]").forEach(el => { el.hidden = el.dataset.page !== page; });
    root.scrollTop = 0;
    $(window).trigger("resize");
    requestAnimationFrame(() => root.querySelector("h1")?.focus({preventScroll:true}));
  });
});
