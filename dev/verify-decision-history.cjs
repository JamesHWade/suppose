// Run from the package root with Playwright on NODE_PATH and Chrome installed.
// Only the temporary installation below is changed during failure injection.
const { chromium } = require("playwright");
const { execFileSync, spawn } = require("node:child_process");
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const os = require("node:os");

async function visit(library, restart) {
  const data = path.join(library, "suppose", "decision-history");
  const file = path.join(data, "correction.json");
  const original = fs.readFileSync(path.join(data, "original.json"));
  const correction = fs.readFileSync(file);
  const app = spawn("Rscript", ["--vanilla", "-e", `
    library(suppose, lib.loc = Sys.getenv("CASE_LIB"))
    shiny::runApp(suppose_app(suppose_worked_example("regression", seed = 1)),
      port = httpuv::randomPort(), host = "127.0.0.1", launch.browser = FALSE)
  `], { cwd: library, env: {...process.env, CASE_LIB: library}, stdio: ["ignore", "inherit", "pipe"] });
  let browser;
  try {
    const url = await new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(Error("App startup timed out")), 60000);
      app.once("exit", () => { clearTimeout(timer); reject(Error("App stopped")); });
      app.once("error", reject);
      app.stderr.on("data", data => {
        process.stderr.write(data);
        const match = String(data).match(/Listening on (http:\/\/127\.0\.0\.1:\d+)/);
        if (match) { clearTimeout(timer); resolve(match[1]); }
      });
    });
    browser = await chromium.launch({ channel: "chrome", headless: true });
    const page = await browser.newPage({ viewport: { width: restart ? 390 : 1360, height: 980 } });
    const errors = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url);
    if (restart) {
      await page.locator('[data-study="history"]:visible').first().click();
      await page.getByText("Examples and local reports", {exact: true}).click();
      await page.locator('[data-study="report"]:visible').click();
    } else {
      await page.locator("#toggle_record").click();
    }
    const panel = page.locator("#decision-panel");
    const toggle = panel.locator(":scope > summary");
    const button = name => panel.getByRole("button", { name, exact: true });
    const table = panel.locator("tbody");
    const save = async () => {
      const download = page.waitForEvent("download");
      await page.locator("#save").click();
      return JSON.parse(fs.readFileSync(await (await download).path()));
    };
    const evidence = async name => {
      if (process.env.REVIEW_SCREENSHOTS) {
        await panel.screenshot({path: path.join(process.env.REVIEW_SCREENSHOTS, name + ".png")});
      }
      const overflow = await page.locator(".inquiry-record").evaluate(el => el.scrollWidth - el.clientWidth);
      assert.ok(overflow <= 1, "Record overflow: " + overflow);
    };
    if (!restart) await toggle.click();
    await panel.getByText(/No decision to inspect/).waitFor();
    const before = await save();
    await evidence(restart ? "files-390" : "files-1360");
    await button("Try the simulated chromatography case").click();
    await panel.getByText("Review the evidence").waitFor();
    assert.deepEqual(await table.locator("td").allInnerTexts(), ["1.6", "Missing", "Unknown"]);
    if (!restart) {
      const bad = JSON.parse(correction);
      bad.correction.members[0].attempt_id = "another attempt";
      fs.writeFileSync(file, JSON.stringify(bad));
      await button("Compare correction").click();
      await button("Try reading again").waitFor();
      assert.deepEqual(await table.locator("td").allInnerTexts(), ["1.6", "Missing", "Unknown"]);
      await evidence("unavailable");
      fs.writeFileSync(file, correction);
      await button("Try reading again").click();
    } else {
      await button("Compare correction").click();
    }
    await panel.getByRole("columnheader", {name: "After correction"}).waitFor();
    assert.deepEqual(await table.locator("td").allInnerTexts(),
      ["1.6", "0", "Missing", "Missing", "Unknown", "Not accepted"]);
    await panel.getByText("Planned and actual").click();
    await panel.getByText(/8 minutes planned .* 9 minutes simulated/).waitFor();
    await panel.getByText(/12 minutes left at the decision/).waitFor();
    assert.match(await panel.innerText(), /Spend unverified/);
    await evidence(restart ? "comparison-390" : "comparison-1360");
    await panel.getByText("Evidence references", {exact: true}).click();
    const ref = label => panel.locator("dl div").filter({
      has: page.getByText(label, {exact: true})
    }).locator("dd").innerText();
    assert.equal(await ref("Original result"), await ref("Replaces"));
    assert.notEqual(await ref("Original result"), await ref("Corrected result"));
    await evidence(restart ? "references-390" : "references-1360");
    await toggle.click();
    await toggle.click();
    await button("Compare correction").waitFor();
    assert.equal(await panel.getByRole("columnheader", {name: "After correction"}).count(), 0);
    await button("Close example").click();
    await panel.getByText(/No decision to inspect/).waitFor();

    // Optionally exercise a fresh service run with its own independent receipt.
    const dir = process.argv[2];
    const report = dir ? fs.readFileSync(path.join(dir, "decision-history.json")) :
      Buffer.from(JSON.stringify({...JSON.parse(original), ...JSON.parse(correction)}));
    const {scope, decision_sha256} = require("./planner-review.json").receipt;
    const receipt = dir ? fs.readFileSync(path.join(dir, "receipt.json")) :
      Buffer.from(JSON.stringify({scope, decision_sha256}));
    const source = JSON.parse(report);
    const upload = async (id, buffer) => {
      await panel.locator("#decision-" + id).setInputFiles({
        name: id + ".json", mimeType: "application/json", buffer
      });
      await panel.locator("#decision-" + id + "_progress")
        .filter({hasText: "Upload complete"}).waitFor({state: "attached"});
    };
    await upload("receipt", receipt);
    if (!restart) {
      const bad = JSON.parse(report);
      bad.decision.reason = "Substituted reason";
      await upload("report", Buffer.from(JSON.stringify(bad)));
      await button("Open report").click();
      await panel.getByText(/original decision could not be verified/).waitFor();
      assert.equal(await table.count(), 0);
      bad.decision = source.decision;
      bad.supersedes_result = "unrelated";
      await upload("report", Buffer.from(JSON.stringify(bad)));
      await button("Open report").click();
      await button("Compare correction").click();
      await panel.getByText(/correction could not be verified/).waitFor();
      assert.equal(await table.locator("td").count(), 2);
      await panel.getByText("Evidence references", {exact: true}).click();
      assert.equal(await ref("Original snapshot"), source.decision.evidence.snapshot_id);
      assert.equal(await panel.getByText("Corrected result").count(), 0);
      assert.deepEqual(await save(), before);
      await button("Close report").click();
    }
    await upload("report", report);
    await button("Open report").click();
    await panel.getByText(/Live access was not checked/).waitFor();
    assert.equal(await table.locator("td").count(), 2);
    await button("Compare correction").click();
    await panel.getByRole("columnheader", {name: "After correction"}).waitFor();
    assert.deepEqual(await table.locator("td").allInnerTexts(),
      ["1.6", "0", "Unknown", "Not accepted"]);
    await panel.getByText("Planned and actual").click();
    assert.match(await panel.innerText(), /1 minute longer/);
    assert.match(await panel.innerText(), /Spend unverified/);
    assert.doesNotMatch(await panel.innerText(), /10-minute limit|minimum 1.5/);
    await evidence(restart ? "local-390" : "local-1360");
    await panel.getByText("Evidence references", {exact: true}).click();
    assert.equal(await ref("Decision digest"), JSON.parse(receipt).decision_sha256);
    assert.equal(await ref("Replaces"), source.original_result);
    assert.equal(await ref("Corrected snapshot"), source.correction.snapshot_id);
    assert.deepEqual(await save(), before);
    await toggle.click();
    await toggle.click();
    await button("Compare correction").waitFor();
    assert.equal(await table.locator("td").count(), 2);
    await button("Close report").click();
    await panel.getByText(/No decision to inspect/).waitFor();
    assert.deepEqual(await save(), before);
    assert.deepEqual(fs.readFileSync(path.join(data, "original.json")), original);
    assert.deepEqual(fs.readFileSync(file), correction);
    assert.deepEqual(errors, []);
    assert.equal(await page.locator(".shiny-output-error:visible").count(), 0);
    console.log(restart ? "PASS local replay after restart at phone width" :
      "PASS original verification, failed correction, retry and unchanged inquiry");
  } finally {
    if (browser) await browser.close();
    app.kill();
  }
}

async function main() {
  const library = fs.mkdtempSync(path.join(os.tmpdir(), "suppose-history-"));
  try {
    execFileSync("R", ["CMD", "INSTALL", "-l", library, "."], {stdio: "inherit"});
    await visit(library, false);
    await visit(library, true);
  } finally {
    fs.rmSync(library, {recursive: true, force: true});
  }
}
main().catch(e => {console.error(e); process.exitCode = 1;});
