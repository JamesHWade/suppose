// Run from the package root with Chrome, Playwright on NODE_PATH and uv.
// Optional arguments: a saved split, a later stop, and a study with a correction.
const { chromium } = require("playwright");
const { spawn } = require("node:child_process");
const { once } = require("node:events");
const assert = require("node:assert/strict");
const path = require("node:path");
const fs = require("node:fs");

async function visit(browser, record, mobile, connected, fresh = false) {
  const app = spawn(
    "Rscript",
    [
      "--vanilla",
      "-e",
      [
        'source("dev/run-conversation.R")',
        "model <- NULL",
        'file <- Sys.getenv("STUDY")',
        fresh
          ? "x <- NULL"
          : "x <- if (nzchar(file)) read_record(file) else conversation_example()",
        connected
          ? [
              "fixture <- httpuv::randomPort()",
              'backend <- processx::process$new("uv", c("run", "--no-project", "python", "dev/inquiry-fixture-server.py", as.character(fixture)),cleanup_tree=TRUE,supervise=TRUE,stderr="")',
              "model <- function() suppose_agent(ellmer::chat_openai_compatible(",
              '  base_url = paste0("http://127.0.0.1:",fixture,"/v1"), model="local-inquiry-fixture",',
              '  credentials=function() "fixture", echo="none"))',
            ].join("\n")
          : "",
        "history <- if (!is.null(model) && !is.null(x)) tempfile()",
        'shiny::runApp(suppose_app(x, agent_factory=model,history_dir=history),host="127.0.0.1",',
        "  port=httpuv::randomPort(), launch.browser=FALSE)",
      ].join("\n"),
    ],
    {
      detached: process.platform !== "win32",
      env: { ...process.env, STUDY: record || "" },
      stdio: ["ignore", "inherit", "pipe"],
    },
  );
  const page = await browser.newPage({
    viewport: { width: mobile ? 390 : 1280, height: 880 },
  });
  const errors = [];
  page.on("pageerror", (e) => errors.push(e.message));
  const capture = async (name) => {
    if (process.env.STUDY_SHOTS) {
      fs.mkdirSync(process.env.STUDY_SHOTS, { recursive: true });
      await page.screenshot({
        path: path.join(process.env.STUDY_SHOTS, name + ".png"),
      });
    }
  };
  const panel = (view) =>
    page.locator('.inquiry-evidence[data-result="' + view + '"]').last();
  const click = async (from, to) =>
    panel(from)
      .locator('[data-view="' + to + '"]')
      .click();
  try {
    const url = await new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(Error("Startup timed out")), 60000);
      app.once("exit", () => {
        clearTimeout(timer);
        reject(Error("App stopped"));
      });
      app.stderr.on("data", (data) => {
        process.stderr.write(data);
        const found = String(data).match(
          /Listening on (http:\/\/127\.0\.0\.1:\d+)/,
        );
        if (found) {
          clearTimeout(timer);
          resolve(found[1]);
        }
      });
    });
    await page.goto(url);
    if (fresh) {
      await page
        .locator("#model_label")
        .filter({ hasText: "local-inquiry-fixture" })
        .waitFor();
      assert.equal(await page.locator(".inquiry-evidence").count(), 0);
      const input = page.getByRole("textbox", { name: "Chat message" });
      await input.fill(
        "I think fewer meetings would help our team finish work sooner.",
      );
      await page
        .getByRole("button", { name: "Send message", exact: true })
        .click();
      const card = page.locator(".inquiry-chat-decision").last();
      await card.getByLabel("Apply as").fill("Analyst");
      await card.getByRole("button", { name: "Apply interpretation" }).click();
      await card.getByText("Review this interpretation").click();
      assert.equal(
        await card.getByLabel("Reviewer", { exact: true }).inputValue(),
        "",
      );
      await card.getByLabel("Reviewer", { exact: true }).fill("Colleague");
      await card
        .getByLabel(/Why does this/)
        .fill("That captures our question.");
      await card.getByLabel(/What could change/).fill("A longer cycle time.");
      await input.fill("What else could affect elapsed days?");
      await input.press("Enter");
      await page
        .locator("#status")
        .filter({ hasText: "No record suggestion was created" })
        .waitFor();
      assert.equal(
        await card.getByLabel(/What could change/).inputValue(),
        "A longer cycle time.",
      );
      const accept = card.getByRole("button", {
        name: "Accept this interpretation",
      });
      await accept.click();
      await page
        .getByText("Confirm that you reviewed the retained interpretation.")
        .first()
        .waitFor();
      await card.getByRole("checkbox").check();
      await accept.click();
      await card.getByText(/Reviewed by Colleague/).waitFor();
      await capture("reviewed");
      assert.deepEqual(errors, []);
      console.log("Passed deliberate review in chat");
      return;
    }
    await page.locator(".inquiry-evidence").first().waitFor();
    const visible = await page.locator("body").innerText();
    assert(!visible.includes("Try it: open Freeze a forecast"));
    assert.equal(await page.locator(".inquiry-evidence svg").count(), 0);
    if (!record) {
      const opening = panel("migration");
      assert.match(
        await opening.innerText(),
        /Defer[\s\S]*Friday[\s\S]*Launch/,
      );
      await capture(connected ? "connected" : "opening");
      if (!connected) {
        await page
          .locator("#open_models")
          .filter({ hasText: "Connect AI" })
          .waitFor();
        await page
          .locator("#status")
          .filter({ hasText: "Connect a model for answers in chat" })
          .waitFor();
        const editor = page.getByRole("textbox", { name: "Chat message" });
        await editor.fill("How should I read this study?");
        await page
          .getByRole("button", { name: "Send message", exact: true })
          .click();
        await page.getByText(/I saved your question/).waitFor();
      }
      await click("migration", "staffing");
      const first = page.locator("[data-result=staffing]").first();
      await first.locator("svg").waitFor();
      const slider = first.locator("input");
      await slider.focus();
      // Keyboard operation as well as pointer interaction.
      await slider.press("Home");
      await slider.press("End");
      await slider.evaluate((el) => {
        el.value = 75;
        el.dispatchEvent(new Event("input", { bubbles: true }));
      });
      await click("staffing", "compare");
      await panel("staffing")
        .getByRole("rowheader", { name: "Preview 75%" })
        .waitFor();
      assert.match(await panel("staffing").innerText(), /6\.48[\s\S]*1\.98/);
      assert.doesNotMatch(await first.innerText(), /Preview 75%/);
      await page.getByText(/Exploring 75% staffing/).waitFor();
      await panel("staffing").scrollIntoViewIfNeeded();
      await capture(connected ? "preview-mobile" : "preview");
      if (connected) {
        const input = page.getByRole("textbox", { name: "Chat message" });
        await input.fill("Fixture: compare the preview with the saved study.");
        await input.press("Enter");
        await page
          .getByText(/LOCAL FIXTURE: The comparison used both/)
          .waitFor();
        // The last visible token precedes the end of the stream and history save.
        await page
          .locator("#status")
          .filter({ hasText: "No record suggestion was created" })
          .waitFor();
        await page
          .getByRole("button", { name: "Send message", exact: true })
          .waitFor();
      } else {
        await click("staffing", "checks");
      }
      await panel("checks").waitFor();
      assert.match(await panel("checks").innerText(), /1\.56[\s\S]*3\.70/);
      assert.match(await panel("checks").innerText(), /no net ranking/);
      await panel("checks").scrollIntoViewIfNeeded();
      await capture(connected ? "tool-result" : "checks");
      if (connected) {
        await page.waitForURL(/shinychat_conversation_id=/);
        await page.reload();
        await page
          .locator("#status")
          .filter({ hasText: "record restored" })
          .waitFor();
        assert.equal(await page.locator(".evidence-focus").count(), 0);
        assert.equal(await page.locator("[data-result=migration]").count(), 0);
        assert(
          !(await page.locator("body").innerText()).includes(
            "Try it: open Freeze a forecast",
          ),
        );
        await page.locator("#study_brief button").click();
        await panel("migration").waitFor();
        assert.equal(await page.locator("[data-result=migration]").count(), 1);
        await page
          .getByText(/LOCAL FIXTURE: The comparison used both/)
          .waitFor();
        await capture("restored");
        await click("migration", "staffing");
        await panel("staffing").getByText("Saved 90%").waitFor();
        await panel("staffing")
          .locator("input")
          .evaluate((el) => {
            el.value = 65;
            el.dispatchEvent(new Event("input", { bubbles: true }));
          });
        await click("staffing", "checks");
        await panel("checks")
          .getByText(/Preview at 65%/)
          .waitFor();
        assert.match(await panel("checks").innerText(), /1\.56[\s\S]*2\.89/);
        await page.getByText(/Exploring 65% staffing/).waitFor();
        await page.locator("#study_brief button").click();
        await page.locator("[data-result=migration]").nth(1).waitFor();
        assert.match(
          await page.locator(".evidence-focus").innerText(),
          /65% staffing.*90%/,
        );
      }
      await page.locator(".evidence-focus button").click();
      await page.locator(".evidence-focus").waitFor({ state: "detached" });
      await page.locator("#study_brief button").click();
      await page
        .locator("[data-result=migration]")
        .nth(connected ? 2 : 1)
        .waitFor();
      assert.equal(
        await opening.innerText(),
        await page.locator("[data-result=migration]").first().innerText(),
      );
    } else if (await panel("batch").count()) {
      assert.match(await panel("batch").innerText(), /Both ovens were ready/);
      if (record.includes("stop"))
        assert.match(
          await panel("batch").innerText(),
          /Stop[\s\S]*calibration/,
        );
      await capture(path.basename(record, ".json"));
      await click("batch", "alternatives");
      await panel("alternatives")
        .getByText(/Model recommendation/)
        .waitFor();
    } else {
      await click("plan", "readings");
      await panel("readings")
        .getByText(/2 of 6 independent/)
        .waitFor();
      assert.match(
        await panel("readings").innerText(),
        /Superseded[\s\S]*49\.2 MPa[\s\S]*Corrected/,
      );
      await panel("readings").scrollIntoViewIfNeeded();
      await capture("readings");
    }
    assert(
      await page
        .locator(".inquiry-evidence")
        .evaluateAll((nodes) =>
          nodes.every(
            (el) =>
              el.scrollWidth <= el.clientWidth + 1 &&
              el.getBoundingClientRect().right <= innerWidth + 1,
          ),
        ),
    );
    assert.deepEqual(errors, []);
    console.log(
      "Passed",
      record || (connected ? "Deputy with fixture" : "local guide"),
    );
  } catch (e) {
    console.error((await page.locator("body").innerText()).slice(-1200));
    await capture("failure");
    throw e;
  } finally {
    await page.close();
    if (app.exitCode == null) {
      const done = once(app, "exit");
      if (process.platform === "win32") app.kill();
      else process.kill(-app.pid, "SIGTERM");
      await done;
    }
  }
}

(async () => {
  const browser = await chromium.launch({ channel: "chrome", headless: true });
  try {
    await visit(browser, null, false, true, true);
    await visit(browser, null, false, false);
    await visit(browser, null, true, true);
    for (const file of process.argv.slice(2))
      await visit(browser, file, true, false);
  } finally {
    await browser.close();
  }
})().catch((e) => {
  console.error(e);
  process.exitCode = 1;
});
