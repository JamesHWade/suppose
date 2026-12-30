// Called by the optional planner integration test with a disposable campaign.
// Each phase starts a fresh R process and a new Chrome profile.
const { chromium } = require("playwright");
const { spawn } = require("node:child_process");
const { once } = require("node:events");
const assert = require("node:assert/strict");
const path = require("node:path");
const fs = require("node:fs");

async function main() {
  const [, , phase, directory] = process.argv;
  assert.ok(["share", "recover"].includes(phase));
  const record = path.join(directory, "record.json");
  const app = spawn("Rscript", ["--vanilla", "dev/run-review-walkthrough.R",
    ...(phase === "recover" ? [record] : [])], { stdio: ["ignore", "inherit", "pipe"] });
  let browser;
  let page;
  const capture = async name => {
    if (process.env.REVIEW_SCREENSHOTS) {
      await page.screenshot({path: path.join(process.env.REVIEW_SCREENSHOTS, name + ".png")});
    }
  };
  try {
    const url = await new Promise((resolve, reject) => {
      const timeout = setTimeout(() => reject(Error("Workbench startup timed out")), 60000);
      app.on("exit", () => { clearTimeout(timeout); reject(Error("Workbench stopped")); });
      app.on("error", reject);
      app.stderr.on("data", data => {
        process.stderr.write(data);
        const match = String(data).match(/Listening on (http:\/\/127\.0\.0\.1:\d+)/);
        if (match) { clearTimeout(timeout); resolve(match[1]); }
      });
    });
    browser = await chromium.launch({channel:"chrome", headless:true});
    page = await browser.newPage({viewport:{width:1360, height:980}});
    const errors = [];
    page.on("pageerror", e => errors.push(e.message));
    const advanced = process.env.REVIEW_ADVANCED === "1";
    const at = name => page.locator((advanced ? "#design-" : "#study-") + name);
    const wait = async (name,text) => at(name).filter({hasText:text}).waitFor({timeout:60000});
    const download = async (button,file) => {
      const event = page.waitForEvent("download");
      await button.click();
      await (await event).saveAs(file);
    };
    await page.goto(url);
    if (advanced) {
      await page.locator("#toggle_record").click();
      const summary = page.locator("#design-panel>summary");
      if (!await summary.isVisible()) await page.locator(".drawer-more-toggle").click();
      await summary.click();
      if (phase === "share") {
        await at("coating").click();
        await wait("preview_card","Stop for now");
        await at("trial_threshold").fill("8");
        await wait("trial_result","low-6 or high-6");
        await at("trial_result").scrollIntoViewIfNeeded();
        await capture("thresholds");
        await at("use_trial").click();
        await wait("preview_card","For review · 8 MPa");
        await at("choice").evaluate(el => el.selectize.setValue("low-6"));
        await at("reason").fill("Prefer the cooler setting in a tie.");
        await at("reviewed").check();
        await at("retain").click();
        await wait("retained","Prefer the cooler setting");
        await download(page.locator("#save"),record);
      }
      await wait("retained","low-6");
    } else {
      const control = name => page.locator('[data-study="' + name + '"]:visible');
      const option = value => page.locator('[data-value="' + value + '"]:visible');
      if (phase === "share") {
        await wait("decision", "Keep the hotter");
        await option("8").press("Enter");
        await wait("decision", "Another batch is worthwhile");
        await capture("thresholds");
        await option("low-6").click();
        await wait("next_decision", "Selected");
        await control("review").click();
        await control("commit").click();
        await wait("message", "confirm your review");
        await at("reason").fill("Prefer the cooler setting in a tie.");
        await at("confirmed").check();
        await control("commit").click();
        await wait("next_decision", "Prefer the cooler setting");
        await download(at("save_file"),record);
      }
      await wait("next_decision", "Prefer the cooler setting");
      await control("history").click();
      await page.getByText("Examples and local reports", {exact: true}).click();
      await control("demo").click();
      await wait("history", "Unknown");
      await control("compare").click();
      await wait("history", "Not accepted");
      const row = at("history").locator("tr").nth(1);
      assert.deepEqual((await row.locator("td").allTextContents()).map(t=>t.trim()), ["1.6","0"]);
      await at("history").getByText("Planned and actual",{exact:true}).click();
      await wait("history", "9 minutes simulated");
      await control("back").click();
      await at("heading").getByRole("button", {name: /Batches/}).click();
      await wait("scores", "+0.12827");
      await option("split").click();
      await wait("next_batch", "Selected");
      await page.setViewportSize({width:390,height:844});
      await option("2").click();
      await wait("scores", "+0.11827");
      await wait("next_batch", "Select one");
      assert(await control("review").isDisabled());
      assert(await at("workspace").evaluate(e => e.scrollWidth <= e.clientWidth + 1));
      await page.setViewportSize({width:1360,height:980});
      await option("decision").click();
      await wait("next_decision", "Prefer the cooler setting");
    }
    await at("prepare_review").click();
    await wait("planner","including viewers");
    const raw = await at("planner").locator("pre").textContent();
    const review = JSON.parse(raw);
    assert.equal(review.threshold,8);
    assert.deepEqual(review.recommended.sort(),["high-6","low-6"]);
    assert.equal(review.choice,"low-6");
    const original = path.join(directory,"review.json");
    if (phase === "share") {
      fs.writeFileSync(original,raw);
      await at("keep_local").click();
      await wait("planner","stays local");
      await at("prepare_review").click();
      await wait("planner","including viewers");
      await at("share_review").click();
      await wait("planner","Waiting for owner approval");
    } else {
      assert.equal(raw,fs.readFileSync(original,"utf8"));
      await at("check_review").click();
      await wait("planner","receipt matches");
      await download(at("save_receipt"),path.join(directory,"recovered.json"));
    }
    for (const width of [1360,390]) {
      await page.setViewportSize({width,height:960});
      await at("check_review").evaluate(el => el.scrollIntoView({block:"end",behavior:"instant"}));
      const overflow = await page.locator(advanced ? ".inquiry-record" : "#study-workspace").evaluate(el => el.scrollWidth-el.clientWidth);
      assert.ok(overflow <= 1, "Page overflow of " + overflow + "px");
      await capture(phase + "-" + width);
    }
    assert.deepEqual(errors,[]);
    assert.equal(await page.locator(".shiny-output-error:visible").count(),0);
    console.log("PASS " + phase);
  } catch(error) {
    if (page) {
      await capture("failure");
      console.error((await page.locator("#study-workspace").innerText()).slice(-1200));
    }
    throw error;
  } finally {
    if (browser) await browser.close();
    if (app.exitCode === null && app.kill()) await once(app,"exit");
  }
}
main().catch(error => { console.error(error); process.exitCode = 1; });
