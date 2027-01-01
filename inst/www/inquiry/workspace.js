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
  // Invalidate on the first edit, even if the user types the old value back
  // or a preview request is still in flight.
  root.addEventListener("input", function (e) {
    if (e.target.closest("[data-page=migration] aside")) {
      return event("migration-edited", true);
    }
    const form = e.target.closest(".reassessment");
    if (!form?.hasAttribute("data-preview")) return;
    form.removeAttribute("data-preview");
    event("action", {action: "cancel-decision"});
  });
  root.addEventListener("click", function (e) {
    const el = e.target.closest("[data-study]");
    if (!el) return;
    const {study: action, key, value} = el.dataset;
    if (action === "close") return close();
    // Text input updates can still be waiting when the user clicks Keep.
    if (action === "keep-migration") {
      const field = id => root.querySelector("#study-migration-" + id);
      return event("migration-submit", {key, choice: field("choice").value,
        reviewer: field("reviewer").value,
        reason: field("reason").value, confirmed: field("confirmed").checked});
    }
    const form = el.closest(".reassessment");
    if (form) {
      const choice = form.querySelector("select");
      const reason = form.querySelector("textarea");
      if (action === "cancel-decision") {
        form.removeAttribute("data-preview");
        choice.value = reason.value = "";
        choice.focus();
        return event("action", {action});
      }
      if (action === "preview-decision") {
        if (!choice.reportValidity() || !reason.reportValidity()) return;
        form.setAttribute("data-preview", "");
      }
      if (action === "record-decision") el.disabled = true;
      return event("action", {action, key, choice: choice.value, reason: reason.value});
    }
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
      if (root.hidden) return;
      if (e.name === "study-decision_preview") {
        root.querySelector(".reassessment[data-preview] .decision-confirmation h3")?.focus();
      }
      if (e.name === "study-migration-results" && e.value) {
        root.querySelector("#study-migration-results h3")?.focus();
      }
      if (e.name === "study-message" && e.value && root.querySelector("#study-history")?.offsetWidth) {
        root.scrollTop = 0;
      }
      if (!target || document.activeElement !== document.body) return;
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
