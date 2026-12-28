// Run with the retained coating record, a directory of six deliveries and an empty output directory.
const { chromium } = require("playwright");
const { spawn } = require("node:child_process");
const { once } = require("node:events");
const assert = require("node:assert/strict");
const path = require("node:path");
const fs = require("node:fs");
const [record, reports, output] = process.argv.slice(2);
const offline = path.resolve(output, "attached.json");
const files = fs
  .readdirSync(reports)
  .filter((name) => /^0[1-6]-.*\.json$/.test(name))
  .sort();
assert.equal(files.length, 6);
fs.mkdirSync(output, { recursive: true });

async function session(reopen) {
  const app = spawn(
    "Rscript",
    ["--vanilla", "dev/run-review-walkthrough.R", reopen ? offline : record],
    {
      stdio: ["ignore", "inherit", "pipe"],
      env: { ...process.env, REVIEW_TEST_PORT: "" },
    },
  );
  let browser, page;
  try {
    const url = await new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(Error("Startup timed out")), 60000);
      app.on("exit", () => {
        clearTimeout(timer);
        reject(Error("Workbench stopped"));
      });
      app.on("error", reject);
      app.stderr.on("data", (data) => {
        process.stderr.write(data);
        const match = String(data).match(
          /Listening on (http:\/\/127\.0\.0\.1:\d+)/,
        );
        if (match) {
          clearTimeout(timer);
          resolve(match[1]);
        }
      });
    });
    browser = await chromium.launch({ channel: "chrome", headless: true });
    page = await browser.newPage({ viewport: { width: 1360, height: 1020 } });
    const errors = [];
    page.on("pageerror", (e) => errors.push(e.message));
    const el = (name) => page.locator("#measurements-" + name);
    const see = async (name, text) =>
      el(name).filter({ hasText: text }).waitFor({ timeout: 30000 });
    const counts = async (a, b) =>
      see(
        "evidence_history",
        a +
          " active " +
          (a === 1 ? "reading" : "readings") +
          " · " +
          b +
          " of 6",
      );
    const preview = async (i) => {
      await el("report").setInputFiles(path.join(reports, files[i]));
      await page
        .locator("#measurements-report_progress")
        .filter({ hasText: "Upload complete" })
        .waitFor({ state: "attached" });
      await el("inspect").click();
    };
    const capture = async (name, locator) => {
      await locator.evaluate((e) =>
        e.scrollIntoView({ block: "center", behavior: "instant" }),
      );
      await page.screenshot({ path: path.join(output, name + ".png") });
    };
    await page.goto(url);
    await page.locator("#toggle_record").click();
    const summary = el("panel").locator(":scope > summary");
    if (!(await summary.isVisible()))
      await page.locator(".drawer-more-toggle").click();
    await summary.click();
    if (!reopen) {
      await counts(0, 0);
      await el("incoming").locator("summary").click();
      await el("reviewer").fill("Synthetic reviewer");
      await el("why").fill("Review the declared independent preparations.");
      for (const [field, value] of [
        ["use", "update"],
        ["seen", "explored"],
      ]) {
        await el(field).evaluate(
          (node, v) => node.selectize.setValue(v),
          value,
        );
      }
      await preview(5);
      await see("evidence_status", "5000 kPa");
      await counts(0, 0);
      await preview(0);
      await see("evidence_preview", "50000 kPa");
      await el("decline_report").click();
      await see("evidence_status", "declined");
      await counts(0, 0);
      for (const [i, a, b] of [
        [0, 1, 1],
        [1, 1, 1],
        [2, 1, 1],
        [3, 2, 1],
        [4, 3, 2],
      ]) {
        await preview(i);
        if (i === 1) {
          await see("evidence_status", "Already attached");
          assert.equal(await el("accept_report").count(), 0);
        } else {
          await see(
            "evidence_preview",
            ["50000", "", "49200", "49300", "50100"][i],
          );
          if (i === 2) {
            await see("evidence_preview", "Replaces");
            await capture("correction", el("evidence_preview"));
            await el("decline_report").click();
            await see("evidence_status", "declined");
            await see("evidence_history", "50000 kPa");
            assert.doesNotMatch(
              await el("evidence_history").innerText(),
              /49200/,
            );
            await el("inspect").click();
            await see("evidence_preview", "49200");
          }
          if (i === 3) await see("evidence_preview", "Same specimen");
          await el("accept_report").click();
          await see("evidence_status", "Evidence attached");
          if (i === 2) await see("evidence_history", "Superseded");
          await see("evidence_history", "Estimated difference 7.99 MPa");
        }
        await counts(a, b);
        console.log(files[i], a, b);
      }
      await preview(5);
      await see("evidence_status", "5000 kPa");
      await counts(3, 2);
      const download = page.waitForEvent("download");
      await page.locator("#save").click();
      await (await download).saveAs(offline);
    } else {
      await counts(3, 2);
      await see("evidence_history", "Superseded");
      await see("evidence_history", "Estimated difference 7.99 MPa");
      await el("reassess").click();
      await see("reassessment", "Resolve repeated readings");
      await see("reassessment", "Candidate for model update");
      assert.doesNotMatch(await el("reassessment").innerText(), /50000/);
      for (const width of [1360, 390]) {
        await page.setViewportSize({ width, height: 1020 });
        await el("reassessment").scrollIntoViewIfNeeded();
        await capture("offline-" + width, el("reassessment"));
        const overflow = await page
          .locator(".inquiry-record")
          .evaluate((e) => e.scrollWidth - e.clientWidth);
        assert.ok(overflow <= 1, "Drawer overflow " + overflow);
      }
      await el("keep").click();
      await see("evidence_status", "Original decision retained");
      await counts(3, 2);
      console.log("PASS offline reopen and reassessment review");
    }
    assert.deepEqual(errors, []);
    assert.equal(await page.locator(".shiny-output-error:visible").count(), 0);
  } catch (e) {
    if (page) {
      await page.screenshot({ path: path.join(output, "failed.png") });
      console.error(
        (await page.locator("#measurements-panel").innerText()).slice(0, 1400),
      );
    }
    throw e;
  } finally {
    if (browser) await browser.close();
    if (app.exitCode === null && app.kill()) await once(app, "exit");
  }
}
session(false)
  .then(() => session(true))
  .catch((e) => {
    console.error(e);
    process.exitCode = 1;
  });
