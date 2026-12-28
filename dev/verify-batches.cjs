// Run from the package root with the saved evidence record and an output directory.
const { chromium } = require("playwright");
const { spawn } = require("node:child_process");
const { once } = require("node:events");
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const [record, output] = process.argv.slice(2);
fs.mkdirSync(output, { recursive: true });
const saved = path.join(output, "reviewed.json");

async function session(mode, bundle) {
  const app = spawn("Rscript", [
    "--vanilla", "dev/run-review-walkthrough.R", ...(bundle ? [bundle] : []),
  ], { env: { ...process.env, REVIEW_TEST_PORT: "" }, stdio: ["ignore", "inherit", "pipe"] });
  let browser, page;
  try {
    const url = await new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(Error("Startup timed out")), 60000);
      app.once("exit", () => {
        clearTimeout(timer);
        reject(Error("Workbench stopped"));
      });
      app.once("error", reject);
      app.stderr.on("data", (data) => {
        process.stderr.write(data);
        const match = String(data).match(/Listening on (http:\/\/127\.0\.0\.1:\d+)/);
        if (match) {
          clearTimeout(timer);
          resolve(match[1]);
        }
      });
    });
    browser = await chromium.launch({ channel: "chrome" });
    page = await browser.newPage({ viewport: { width: 1280, height: 980 } });
    page.setDefaultTimeout(15000);
    const errors = [];
    page.on("pageerror", (e) => errors.push(e.message));
    const el = (id) => page.locator("#design-batches-" + id);
    const see = (id, text) => el(id).filter({ hasText: text }).waitFor();
    const click = (id) => el(id).click();
    const text = async (id, value) => {
      await el(id).fill(value);
      await el(id).press("Tab");
    };
    const compare = async (expected) => {
      console.log("Compare", expected);
      await click("compare");
      await see("result", expected);
    };
    const invalidate = async (field, value) => {
      await text(field, value);
      await see("status", "Comparison changed");
      await el("save").waitFor({ state: "detached" });
      assert.equal(await el("result").innerText(), "");
    };
    const layout = async (width, target, file) => {
      await page.setViewportSize({ width, height: 980 });
      await target.evaluate(e => e.scrollIntoView({ block: "center", behavior: "instant" }));
      await page.screenshot({ path: path.join(output, file + "-" + width + ".png") });
      const overflow = await page.locator(".inquiry-record").evaluate(
        e => e.scrollWidth - e.clientWidth);
      assert.ok(overflow <= 1, "Drawer overflow " + overflow);
      const broken = await page.locator(".batch-number:visible").evaluateAll(
        spans => spans.filter(s => s.innerText.match(/^[+-]?\d+\.\d+$/) && s.getClientRects().length > 1).map(s=>s.innerText));
      assert.deepEqual(broken, [], "Keep decimal values together");
    };
    const save = async (id, reason) => {
      await el("choice").selectOption(id);
      await text("reason", reason);
      await el("confirmed").check();
      await click("save");
      await see("status", "Batch review saved");
      await el("save").waitFor({ state: "detached" });
    };
    await page.goto(url);
    await page.locator("#toggle_record").click();
    const panel = page.locator("#design-panel > summary");
    if (!(await panel.isVisible())) await page.locator(".drawer-more-toggle").click();
    await panel.click();
    await el("panel").locator(":scope > summary").click();
    if (mode === "empty") {
      await see("context", "Comparison unavailable");
      assert.equal(await el("compare").count(), 0);
    } else if (mode === "compare") {
      await see("context", "Later readings stay in history");
      await text("threshold", "7");
      await compare("Stop for now");
      await see("result", "-0.00973");
      await invalidate("threshold", "8");
      await compare("These batches tie");
      await see("result", "+0.12070");
      await el("add").check();
      await see("count", "6 of 6");
      await el("save").waitFor({ state: "detached" });
      await compare("+0.12827");
      await el("result").getByText("Why compare them together?").click();
      await see("result", "0.19906");
      await el("confirmed").check();
      await invalidate("first", "145");
      await compare("145 °C");
      assert.equal(await el("confirmed").isChecked(), false);
      await invalidate("n_first", "4");
      await see("count", "7 requested");
      await click("compare");
      await see("status", "6 available");
      assert.equal(await el("save").count(), 0);
      await text("first", "140");
      await text("n_first", "3");
      await text("split_cost", "0.0175");
      await compare("Too close to rank");
      await invalidate("split_cost", "0.02");
      await compare("+0.11827");
      await el("result").getByText("How certain is the ranking?").click();
      await see("result", "100,000 shared cases");
      for (const width of [1280, 390, 320])
        await layout(width, el("result").locator("table").first(), "ranking");
      await page.setViewportSize({ width: 1280, height: 980 });
      await el("loss").locator('[value="quadratic"]').check();
      await el("save").waitFor({ state: "detached" });
      await click("compare");
      await see("status", "Comparison unavailable");
      await text("cost_squared", "0.01");
      await text("split_cost_squared", "0.02");
      await compare("Simulated quadratic benefit");
      await click("cancel");
      await see("status", "Comparison canceled");
      await el("loss").locator('[value="linear"]').check();
      await compare("+0.11827");
      await el("choice").selectOption("split");
      await see("tradeoff", "0.00243");
      await click("save");
      await see("status", "Review the batch assumptions");
      await save("split", "Both ovens are ready. I want a direct comparison.");
      await see("history", "Saved choice 3 at 140");
      await text("threshold", "7");
      await compare("Stop for now");
      await save("stop", "Keep the remaining material.");
      await text("threshold", "8");
      await compare("These batches tie");
      await save("low-6", "Keep the cooler setting.");
      await el("history").locator("summary").filter({hasText:"Saved choice"}).nth(2).waitFor();
      const download = page.waitForEvent("download");
      await page.locator("#save").click();
      await (await download).saveAs(saved);
    } else {
      const history = el("history");
      const choices = history.locator(":scope > details > summary");
      await choices.nth(2).waitFor();
      assert.deepEqual(await choices.allInnerTexts(), [
        "Saved choice 6 at 140 °C","Saved choice Stop","Saved choice 3 at 140 °C + 3 at 160 °C"
      ]);
      await choices.nth(2).click();
      await see("history", "Both ovens are ready");
      await see("history", "+0.11827");
      await see("history", "These batches tie");
      await layout(390, history.locator("table:visible").first(), "reopened");
    }
    assert.deepEqual(errors, []);
    assert.equal(await page.locator(".shiny-output-error:visible").count(), 0);
    console.log("PASS " + mode);
  } catch (error) {
    if (page) {
      await page.screenshot({ path: path.join(output, "failed.png") });
      console.error((await page.locator("#design-batches-panel").innerText()).slice(-1800));
    }
    throw error;
  } finally {
    if (browser) await browser.close();
    if (app.exitCode === null && app.kill()) await once(app, "exit");
  }
}
session("empty")
  .then(() => session("compare", record))
  .then(() => session("reopen", saved))
  .catch(e => { console.error(e); process.exitCode = 1; });
