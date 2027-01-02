(() => {
  document.addEventListener("input", (event) => {
    const slider = event.target.closest(".evidence-range input");
    if (slider)
      slider.parentElement.querySelector("output").value =
        Number(slider.value).toFixed(0) + "%";
  });
  document.addEventListener("click", (event) => {
    const button = event.target.closest("button.evidence-action");
    if (!button) return;
    const card = button.closest(".inquiry-evidence, .inquiry-evidence-link");
    const view = button.dataset.view;
    const action = { view, basis: card?.dataset.basis };
    if (view === "compare") {
      action.view = "staffing";
      action.staffed =
        Math.round(Number(card.querySelector("input").value)) / 100;
    } else if (button.dataset.staffed !== undefined) {
      action.staffed = Number(button.dataset.staffed);
    }
    Shiny.setInputValue("inquiry_evidence", action, { priority: "event" });
  });
})();
