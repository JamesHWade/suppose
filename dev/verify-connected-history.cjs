// Invoked by measure-service's disposable qualify_bo_decision.py --client.
const { chromium } = require("playwright");
const { spawn } = require("node:child_process");
const { once } = require("node:events");
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");

const record = path.resolve("study.json");
const saved = path.resolve("investigation.json");
const publicEnv = Object.fromEntries(Object.entries(process.env).filter(([k]) => !k.startsWith("MEASURE_")));
function checkPrivate(text) {
  for (const key of ["MEASURE_BO_API_KEY", "MEASURE_BO_VIEWER_KEY", "MEASURE_BO_API_ROOT", "MEASURE_HISTORY_PYTHON", "MEASURE_MCP_DATA_DIR"]) {
    if (!process.env[key]) continue;
    assert(!text.includes(process.env[key]), "Host configuration leaked");
  }
}

async function visit(phase, exercise) {
  const offline = phase === "offline";
  const env = offline ? publicEnv : {...process.env};
  if (phase === "viewer") env.MEASURE_BO_API_KEY = env.MEASURE_BO_VIEWER_KEY;
  delete env.MEASURE_BO_VIEWER_KEY;
  let dropped = 0;
  const app = spawn("Rscript", ["--vanilla", "dev/run-connected-history.R", offline ? saved : record, phase], {
    cwd: path.resolve(__dirname, ".."), env,
    stdio: ["ignore", "inherit", "pipe"]
  });
  let browser;
  try {
    const url = await new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(Error("App startup timed out")), 60000);
      app.once("exit", () => { clearTimeout(timer); reject(Error("App stopped")); });
      app.once("error", reject);
      app.stderr.on("data", data => {
        process.stderr.write(data);
        if (String(data).includes("Dropped reply: already_recorded")) dropped++;
        const match = String(data).match(/Listening on (http:\/\/127\.0\.0\.1:\d+)/);
        if (match) { clearTimeout(timer); resolve(match[1]); }
      });
    });
    browser = await chromium.launch({ channel: "chrome", headless: true, env: publicEnv });
    const page = await browser.newPage({ viewport: { width: ["start", "record"].includes(phase) ? 1360 : 390, height: 900 } });
    let pickers = 0;
    const errors = [];
    page.on("filechooser", () => pickers++);
    page.on("pageerror", e => errors.push(e.message));
    page.on("websocket", socket => socket.on("framereceived", ({payload}) => {
      try { checkPrivate(String(payload)); } catch (e) { errors.push(e.message); }
    }));
    const button = action => page.locator('[data-study="' + action + '"]:visible');
    const panel = page.locator("#study-history");
    const download = async id => {
      const pending = page.waitForEvent("download");
      await page.locator("#study-" + id).click();
      const text = fs.readFileSync(await (await pending).path(), "utf8");
      checkPrivate(text);
      return text;
    };
    await page.goto(url);
    await page.locator("#study-open.shiny-bound-input").click();
    const before = await download("save_file");
    if (phase === "start") {
      await button("history").click();
    } else {
      await button("close").first().click();
      await page.locator("#study-history_open").click();
    }
    await panel.locator(".sheet").first().waitFor();
    if (exercise) {
      await exercise({page, panel, button});
      if (phase === "lost") assert.equal(dropped, 1);
    } else {
      await readOnly({page, panel, button, phase, offline, download});
    }
    checkPrivate(await page.content());
    assert.deepEqual(JSON.parse(await download("save_file")), JSON.parse(before));
    assert.equal(pickers, 0);
    assert.deepEqual(errors, []);
    console.log("PASS", phase, "zero file pickers, unchanged inquiry");
  } finally {
    if (browser) await browser.close();
    if (app.exitCode === null) {
      const done = once(app, "exit");
      app.kill();
      await done;
    }
  }
}

async function readOnly({page, panel, button, phase, offline, download}) {
  if (!offline) {
    assert.match(await panel.innerText(), /Select a preview/);
    assert.equal(await panel.locator("table").count(), 0);
    await button("select-history").first().click();
  }
  await panel.getByText("Original choice", {exact:true}).waitFor();
  const text = await panel.innerText();
  assert.match(text, /Review the evidence/);
  assert.match(text, /C has no assignment/);
  assert.match(text, /Reassess the choice/);
  assert.match(text, /8 minutes planned .* 9 minutes simulated/);
  assert.match(text, /12 minutes left at the decision/);
  assert.match(text, /Spend unverified/);
  assert.deepEqual(await panel.locator("tbody td").allInnerTexts(), ["1.6", "0", "C", "C", "Unknown", "Not accepted"]);
  assert.match(text, offline ? /Live access and source records were not checked/ : /planner confirmed access/);
  assert(await page.locator("#study-workspace").evaluate(e => e.scrollWidth <= e.clientWidth + 1));
  assert.equal(await panel.locator(".reassessment").count(), 0);
  if (phase === "start") fs.writeFileSync(saved, await download("offline"));
  if (phase === "restart") {
    const reply = once(process.stdin, "data");
    console.log("REVOKE");
    assert.equal(String((await reply)[0]).trim(), "REVOKED");
    process.stdin.pause();
    await panel.getByText("Refresh history", {exact: true}).click();
    await panel.getByText(/Access denied/).waitFor();
    assert.equal(await panel.locator("table, .history-preview, a").count(), 0);
    assert.doesNotMatch(await panel.innerText(), /Review the evidence|C has no assignment|12 minutes/);
  }
}

module.exports = {visit};
if (require.main === module) (async () => {
  await visit("start");
  await visit("restart");
  await visit("offline");
})().catch(e => { console.error(e); process.exitCode = 1; });
