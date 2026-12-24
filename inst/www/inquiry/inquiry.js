$(document).on("shiny:inputchanged", function (e) {
  if (["inquiry_message_edit", "inquiry_message_navigate"].includes(e.name))
    e.preventDefault();
});

(function () {
  const allowedSections = new Set([
    "proposal_card",
    "model_card",
    "review-panel",
    "edit-panel",
    "expectation-panel",
    "expectation_check-panel",
    "model_reference-panel",
    "artifact-panel",
    "import-panel",
    "prospective-panel",
    "forecast-panel",
    "forecast-belief_step",
    "forecast-scenario_step",
    "forecast-results_step",
    "forecast-freeze_step",
    "projection-panel",
    "measurements-panel",
    "learning-panel",
    "sensitivity-panel",
    "extension-panel",
    "regression-panel",
    "design-panel",
    "regression_test-panel",
    "regression_sensitivity-panel",
    "analyses-panel",
    "history-panel",
    "files-panel",
  ]);

  let dormantCount = 0;

  function syncGroupVisibility() {
    const container = document.querySelector(".inquiry-record");
    if (!container) return;
    const showAll = container.classList.contains("show-all-methods");
    const children = Array.from(container.children);
    for (let i = 0; i < children.length; i++) {
      const el = children[i];
      if (!el.classList.contains("drawer-group-label")) continue;
      let hasVisible = false;
      for (let j = i + 1; j < children.length; j++) {
        const next = children[j];
        if (
          next.classList.contains("drawer-group-label") ||
          next.classList.contains("drawer-more-wrap")
        ) {
          break;
        }
        if (showAll || !next.classList.contains("is-dormant") || next.open) {
          hasVisible = true;
          break;
        }
      }
      el.classList.toggle("is-empty-group", !hasVisible);
    }
    const toggle = container.querySelector(".drawer-more-toggle");
    if (toggle) {
      const wrap = toggle.closest(".drawer-more-wrap");
      if (wrap) wrap.hidden = dormantCount === 0;
      toggle.setAttribute("aria-expanded", String(showAll));
      toggle.textContent = showAll
        ? "Hide inactive methods"
        : `Show all methods (${dormantCount} more)`;
    }
  }

  function openSection(id) {
    if (!allowedSections.has(id)) return;
    const panel = document.getElementById(id);
    if (!panel) return;
    let revealed = false;
    for (let part = panel; part; part = part.parentElement) {
      if (part.classList && part.classList.contains("is-dormant")) {
        part.classList.remove("is-dormant");
        dormantCount = Math.max(0, dormantCount - 1);
        revealed = true;
      }
      if (part.tagName === "DETAILS") part.open = true;
    }
    if (revealed) syncGroupVisibility();
    setTimeout(function () {
      panel.scrollIntoView({ block: "start", behavior: "smooth" });
      panel.classList.remove("suppose-panel-flash");
      void panel.offsetWidth;
      panel.classList.add("suppose-panel-flash");
    }, 250);
  }

  document.addEventListener("click", function (e) {
    const jump = e.target.closest(".drawer-jump");
    if (jump && jump.dataset.target) {
      openSection(jump.dataset.target);
      return;
    }
    const review = e.target.closest(".inquiry-open-review");
    if (review) {
      if (window.Shiny && typeof Shiny.setInputValue === "function") {
        Shiny.setInputValue("open_review_panel", Date.now(), {
          priority: "event",
        });
      }
      return;
    }
    const more = e.target.closest(".drawer-more-toggle");
    if (more) {
      const container = document.querySelector(".inquiry-record");
      if (container) {
        container.classList.toggle("show-all-methods");
        syncGroupVisibility();
      }
      return;
    }
    const toggle = e.target.closest(".drawer-width-toggle");
    if (toggle) {
      const wide = document.body.classList.toggle("suppose-drawer-wide");
      toggle.setAttribute("aria-pressed", String(wide));
      toggle.textContent = wide ? "Compact" : "Widen";
    }
  });

  $(document).on("shiny:connected", function () {
    Shiny.addCustomMessageHandler("suppose-open-section", openSection);

    Shiny.addCustomMessageHandler("suppose-record-waiting", function (waiting) {
      const btn = document.getElementById("toggle_record");
      if (btn) btn.classList.toggle("is-waiting", Boolean(waiting));
    });

    Shiny.addCustomMessageHandler("suppose-section-badges", function (badges) {
      if (!badges || typeof badges !== "object") return;
      for (const [id, info] of Object.entries(badges)) {
        const panel = document.getElementById(id);
        if (!panel) continue;
        const summary = panel.querySelector(":scope > summary");
        if (!summary) continue;
        if (info && info.badge) {
          summary.setAttribute("data-badge", String(info.badge));
        } else {
          summary.removeAttribute("data-badge");
        }
        if (info && info.attention) {
          panel.setAttribute("data-attention", "true");
        } else {
          panel.removeAttribute("data-attention");
        }
      }
    });

    Shiny.addCustomMessageHandler("suppose-active-panels", function (payload) {
      if (!payload || !Array.isArray(payload.optional)) return;
      const active = new Set(payload.active || []);
      let hidden = 0;
      for (const id of payload.optional) {
        const panel = document.getElementById(id);
        if (!panel) continue;
        const isDormant = !active.has(id) && !panel.open;
        panel.classList.toggle("is-dormant", isDormant);
        if (isDormant) hidden++;
      }
      dormantCount = hidden;
      syncGroupVisibility();
    });
  });
})();
