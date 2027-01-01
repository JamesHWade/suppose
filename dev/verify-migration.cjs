// From the package root with Chrome installed and Playwright on NODE_PATH.
const { chromium } = require("playwright");
const { spawn } = require("node:child_process");
const { once } = require("node:events");
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const os = require("node:os");

async function visit(file, restart) {
  const app = spawn("Rscript", ["--vanilla", "-e", `
    pkgload::load_all(quiet = TRUE)
    file <- commandArgs(trailingOnly = TRUE)[1]
    record <- if (file.exists(file)) file else suppose_worked_example("migration")
    shiny::runApp(suppose_app(record), host = "127.0.0.1",
      port = httpuv::randomPort(), launch.browser = FALSE)
  `, file], {stdio: ["ignore", "inherit", "pipe"]});
  let browser;
  try {
    const url = await new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(Error("Startup timed out")), 60000);
      app.once("exit", () => { clearTimeout(timer); reject(Error("App stopped")); });
      app.stderr.on("data", data => {
        process.stderr.write(data);
        const match = String(data).match(/Listening on (http:\/\/127\.0\.0\.1:\d+)/);
        if (match) { clearTimeout(timer); resolve(match[1]); }
      });
    });
    browser = await chromium.launch({channel: "chrome", headless: true});
    const page = await browser.newPage({viewport: {width: restart ? 390 : 1360, height: 920}});
    const errors = [];
    const keep = page.getByRole("button", {name: "Keep decision", exact: true});
    page.on("pageerror", e => errors.push(e.message));
    const field = id => page.locator("#study-migration-" + id);
    const compare = async text => {
      await field("choice").waitFor({state: "hidden"});
      await field("compare").click();
      await field("results").filter({hasText: text}).waitFor();
    };
    await page.goto(url);
    await page.locator("#study-open.shiny-bound-input").click();
    await field("context").getByText(/14 of 60/).waitFor();
    if (!restart) {
      await compare("No net ranking");
      await field("price").selectOption("0.25");
      await field("hours").fill("1");
      await compare("No check fits the hours left");
      assert.equal(await field("choice").locator("option[value='roster']").count(), 0);
      await field("hours").fill("2");
      await field("price").selectOption("1");
      await compare("No feasible check has a positive net benefit");
      await field("staffed").selectOption("unknown");
      await compare("No ranking. Supply a staffing probability");
      assert.equal(await field("results").locator(".migration-points").count(), 0);
      await field("staffed").selectOption("0.9");
      await field("price").selectOption("0.25");
      await compare("Tied checks");
      assert.equal(await field("choice").inputValue(), "");
      await field("choice").selectOption("call");
      await field("confirmed").check();
      await field("penalty").fill("70");
      await compare(/Highest expected points now .* Pilot/);
      assert.equal(await field("confirmed").isChecked(), false);
      await field("penalty").fill("30");
      await compare("Tied checks");
      await field("choice").selectOption("defer");
      await field("reviewer").fill("Operations reviewer");
      await field("reason").fill("Wait until the staffing review.");
      await keep.click();
      await field("status").filter({hasText: "Confirm your review"}).waitFor({timeout: 6000});
      await field("confirmed").check();
      await keep.click();
    }
    const saved = field("saved");
    const summary = saved.locator("summary").first();
    await summary.waitFor({timeout: 10000}).catch(async e => {
      console.error(await field("status").innerText(), await saved.innerText(), errors);
      throw e;
    });
    assert.match(await summary.innerText(), /Saved decision.*No check.*Defer/s);
    await summary.click();
    const text = await saved.innerText();
    assert.match(text, /Operations reviewer/);
    assert.match(text, /Wait until the staffing review/);
    assert.match(text, /Tied checks/);
    assert.match(text, /Warning .*Staffing chance 50.0%. Choose Pilot/);
    assert.match(text, /If we knew adoption fell short, choose Launch. If it met the target, choose Launch/);
    assert.match(text, /1.56\s+0.50\s+1.06/);
    assert.equal(await saved.locator("table").evaluate(el => el.offsetWidth <= el.parentElement.clientWidth + 1), true);
    assert.equal(await page.locator("#study-workspace").evaluate(el => el.scrollWidth <= el.clientWidth + 1), true);
    if (process.env.REVIEW_SCREENSHOTS) {
      await page.screenshot({path: path.join(process.env.REVIEW_SCREENSHOTS, restart ? "phone.png" : "desktop.png")});
    }
    if (!restart) {
      const download = page.waitForEvent("download");
      await page.locator("#study-save_file").click();
      await (await download).saveAs(file);
      const record = JSON.parse(fs.readFileSync(file, "utf8"));
      assert.equal(record.migration_reviews.length, 1);
      assert.deepEqual(record.migration_reviews[0].comparison.recommended, ["roster", "call"]);
      assert.deepEqual(record.migration_reviews[0].choice, ["none"]);
      assert.deepEqual(record.migration_reviews[0].action, ["defer"]);
      assert.equal(record.forecast_assessments.length, 3);
    }
    assert.deepEqual(errors, []);
    assert.equal(await page.locator(".shiny-output-error:visible").count(), 0);
    console.log("PASS", restart ? "reopened review at phone width" : "compare, edit, override and save");
  } finally {
    if (browser) await browser.close();
    if (app.exitCode === null) {
      const done = once(app, "exit");
      app.kill();
      await done;
    }
  }
}

async function main() {
  const tmp = fs.mkdtempSync(path.join(os.tmpdir(), "suppose-migration-"));
  try {
    const file = path.join(tmp, "migration.json");
    await visit(file, false);
    await visit(file, true);
  } finally {
    fs.rmSync(tmp, {recursive: true, force: true});
  }
}
main().catch(e => { console.error(e); process.exitCode = 1; });
