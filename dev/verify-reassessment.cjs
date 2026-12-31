// Run inside qualify_bo_decision.py --with-owner --client (see decision-history.md).
const {visit} = require("./verify-connected-history.cjs");
const {once} = require("node:events");
const assert = require("node:assert/strict");

const reason = "B's corrected resolution is zero. C still has no assignment.";
const alternative = "Review the missing assignment before changing the method.";
const revision = (ui, n) => ui.button("select-history").filter({hasText: "Decision revision " + n});

async function inspect(ui) {
  await revision(ui, 1).click();
  await ui.panel.getByText("Original choice", {exact: true}).waitFor();
  assert.match(await ui.panel.innerText(), /C has no assignment/);
  assert.deepEqual(await ui.panel.locator("tbody td").allInnerTexts(),
    ["1.6", "0", "C", "C", "Unknown", "Not accepted"]);
  await ui.panel.getByText("Evidence references", {exact: true}).click();
  const snapshots = await ui.panel.locator("dl div").filter({has: ui.page.getByText(/^(Original|Corrected) snapshot$/)})
    .locator("dd code").allInnerTexts();
  assert.equal(snapshots.length, 2);
  assert.notEqual(snapshots[0], snapshots[1]);
  return snapshots;
}

async function prepare(ui, text = reason) {
  const {panel, button} = ui;
  const choice = panel.getByLabel("Next choice");
  assert.equal(await choice.inputValue(), "");
  await choice.selectOption(text === reason ? "revise_method" : "review_evidence");
  await panel.getByLabel("Reason", {exact: true}).fill(text);
  await button("preview-decision").click();
}

async function preview(ui, text = reason) {
  const {panel, button} = ui;
  await button("record-decision").waitFor();
  const section = panel.locator(".decision-confirmation");
  assert.match(await section.innerText(), /Every member/);
  assert.ok((await section.innerText()).includes(process.env.MEASURE_BO_CAMPAIGN_ID));
  assert.ok((await section.innerText()).includes(text));
  assert(await ui.page.locator("#study-workspace").evaluate(e => e.scrollWidth <= e.clientWidth + 1));
}

async function main() {
  await visit("viewer", async ui => {
    await inspect(ui);
    await prepare(ui);
    const denied = ui.page.locator("#study-message").filter({hasText: /Only the campaign owner/});
    await ui.button("record-decision").or(denied).first().waitFor();
    if (await ui.button("record-decision").count()) await ui.button("record-decision").click();
    await denied.waitFor();
    assert.equal(await ui.panel.locator("table").count(), 0);
  });

  let snapshots;
  await visit("record", async owner => {
    snapshots = await inspect(owner);
    await prepare(owner);
    await preview(owner);
    await owner.panel.getByLabel("Reason", {exact: true}).fill("Edited");
    await owner.button("record-decision").waitFor({state: "hidden"});
    await owner.panel.getByLabel("Reason", {exact: true}).fill(reason);
    assert.equal(await owner.button("record-decision").count(), 0);
    await owner.button("preview-decision").click();
    await preview(owner);
    await owner.panel.getByLabel("Next choice").selectOption("review_evidence");
    await owner.button("record-decision").waitFor({state: "hidden"});
    await owner.button("cancel-decision").click();
    await prepare(owner);
    await preview(owner);
    await owner.button("cancel-decision").click();
    await owner.button("record-decision").waitFor({state: "hidden"});
    await prepare(owner);
    await preview(owner);
    const references = owner.panel.locator(".decision-confirmation details");
    await references.locator("summary").click();
    assert.ok((await references.innerText()).includes(snapshots[1]));

    // Two other sessions prepare against revision 1 before the first confirmation.
    await visit("race", async rival => {
      await inspect(rival);
      await prepare(rival, alternative);
      await preview(rival, alternative);
      await visit("lost", async duplicate => {
        await inspect(duplicate);
        await prepare(duplicate);
        await preview(duplicate);
        await owner.button("record-decision").dblclick();
        await owner.page.getByText(/Decision recorded\. Campaign members/).waitFor();
        await revision(owner, 2).waitFor();
        assert.equal(await owner.button("select-history").count(), 2);
        await rival.button("record-decision").click();
        await rival.page.getByText(/changed first/).waitFor();
        await revision(rival, 2).waitFor();
        assert.ok((await revision(rival, 2).innerText()).includes(reason));
        await duplicate.button("record-decision").click();
        await duplicate.page.getByText(/Check History before trying again/).waitFor();
        assert.equal(await duplicate.button("record-decision").count(), 0);
        await duplicate.panel.getByText("Refresh history", {exact:true}).click();
        await revision(duplicate, 2).waitFor();
        assert.equal(await duplicate.button("select-history").count(), 2);
      });
    });
  });

  const reply = once(process.stdin, "data");
  console.log("RESTART");
  const line = String((await reply)[0]).trim();
  process.stdin.pause();
  assert.match(line, /^RESTARTED http:\/\/127\.0\.0\.1:\d+\/api\/v1\/$/);
  process.env.MEASURE_BO_API_ROOT = line.split(" ")[1];
  await visit("reopen", async ui => {
    assert.equal(await ui.button("select-history").count(), 2);
    assert.deepEqual(await inspect(ui), snapshots);
    assert.match(await ui.panel.innerText(), /later decision is already in History/);
    assert.equal(await ui.panel.locator(".reassessment").count(), 0);
    await ui.panel.getByText("Refresh history", {exact:true}).click();
    await revision(ui, 2).click();
    await ui.panel.getByRole("heading", {name:"Decision revision 2"}).waitFor();
    const text = await ui.panel.innerText();
    assert.ok(text.includes(reason));
    assert.match(text, /Revise the method/);
    assert.match(text, /Remaining time unknown/);
    assert.deepEqual(await ui.panel.locator("tbody td").allInnerTexts(), ["0", "C", "Not accepted"]);
    assert.equal(await ui.panel.locator(".reassessment").count(), 0);
    await ui.panel.getByText("Evidence references", {exact:true}).click();
    assert.ok((await ui.panel.innerText()).includes(snapshots[1]));
    assert.ok(!(await ui.panel.innerText()).includes(snapshots[0]));
  });
}
main().catch(e => { console.error(e); process.exitCode = 1; });
