// 操作マニュアルのスクリーンショットを撮る。
// 使い方: manual/ で `npm run shots`（R と pkgload、Playwright の Chromium が必要）
//
// デモのプロジェクト（prep(demo = TRUE)）でアプリを起動し、Step0〜4 を順に操作して
// manual/images/ に PNG を保存する。画面に出る一時フォルダのパスは、撮る前に表示だけを
// 例のパス（L:/ゼミマッチング）に置き換える。
import { spawn } from "node:child_process";
import { mkdirSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { chromium } from "playwright";

const here = dirname(fileURLToPath(import.meta.url));
const images = join(here, "..", "images");
const PORT = 7654;
const SHOW_PREFIX = "L:/ゼミマッチング";
mkdirSync(images, { recursive: true });

// --- アプリの起動と停止 ---
function startApp(name) {
  return new Promise((resolve, reject) => {
    const proc = spawn("Rscript", [join(here, "serve.R"), name, String(PORT)], {
      stdio: ["ignore", "pipe", "inherit"],
      cwd: join(here, "..", ".."), // リポジトリのルート（renv が有効になる）
    });
    let buf = "";
    proc.stdout.on("data", (d) => {
      buf += d.toString();
      const m = buf.match(/READY (.+)\n/);
      if (m) resolve({ proc, parent: m[1].trim() });
    });
    proc.on("exit", (code) => reject(new Error(`serve.R exited (${code})`)));
  });
}

async function waitForServer() {
  for (let i = 0; i < 60; i++) {
    try {
      const r = await fetch(`http://127.0.0.1:${PORT}/`);
      if (r.ok) return;
    } catch {}
    await new Promise((r) => setTimeout(r, 500));
  }
  throw new Error("app did not start");
}

function stopApp(proc) {
  return new Promise((resolve) => {
    proc.removeAllListeners("exit");
    proc.on("exit", resolve);
    proc.kill("SIGTERM");
  });
}

// --- 画面の操作 ---
async function maskPaths(page, parent) {
  await page.evaluate(
    ([prefixes, show]) => {
      const fix = (s) => prefixes.reduce((t, p) => t.split(p).join(show), s);
      document.querySelectorAll("input[type=text]").forEach((el) => {
        el.value = fix(el.value);
      });
      const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
      for (let n = walker.nextNode(); n; n = walker.nextNode()) {
        if (prefixes.some((p) => n.nodeValue.includes(p))) n.nodeValue = fix(n.nodeValue);
      }
    },
    [[parent, parent.replace(/^\/private/, "")], SHOW_PREFIX],
  );
}

async function shot(page, parent, name, opts = {}) {
  await maskPaths(page, parent);
  await page.waitForTimeout(300);
  await page.screenshot({ path: join(images, `${name}.png`), fullPage: !opts.viewport });
  console.log("saved", name);
}

async function setPath(page, id, value) {
  await page.evaluate(
    ([sel, v]) => {
      const el = document.querySelector(sel);
      el.value = v;
      window.jQuery(el).trigger("change");
    },
    [`#${id}-txt`, value],
  );
  await page.waitForTimeout(300);
}

async function openTab(page, value) {
  await page.click(`a.nav-link[data-value="${value}"]`);
  await page.waitForTimeout(500);
}

// inner を含むアコーディオンの項目を開く
async function openPanel(page, inner) {
  const header = page
    .locator(".accordion-item")
    .filter({ has: page.locator(inner) })
    .locator("button.accordion-button");
  if ((await header.getAttribute("aria-expanded")) !== "true") await header.click();
  await page.waitForTimeout(500);
}

async function checkAll(page, step) {
  await openPanel(page, `#${step}-check`);
  const boxes = page.locator(`#${step}-check input[type=checkbox]`);
  for (let i = 0; i < (await boxes.count()); i++) await boxes.nth(i).check();
  await page.waitForTimeout(300);
}

async function closeModal(page) {
  await page.locator(".modal.show button[data-bs-dismiss='modal'], .modal.show button[data-dismiss='modal']").first().click();
  await page.waitForTimeout(500);
}

async function closeAlert(page) {
  await page.locator(".sweet-alert button.confirm").click();
  await page.waitForTimeout(500);
}

async function runStep(page, step) {
  await page.click(`#${step}-btn`);
  await page.locator(".shiny-notification", { hasText: "完了しました" }).waitFor({ timeout: 120000 });
  await page.locator(`#${step}-match-result table tbody tr`).first().waitFor();
  await page.waitForTimeout(800);
}

// --- 撮影の本体 ---
const browser = await chromium.launch();
const context = await browser.newContext({ viewport: { width: 1280, height: 900 }, locale: "ja-JP" });
const page = await context.newPage();

let { proc, parent } = await startApp("matching26");
await waitForServer();
const project = `${parent}/matching26`;
const moodle = `${project}/Moodle`;

try {
  await page.goto(`http://127.0.0.1:${PORT}/`);
  await page.locator("a.nav-link[data-value='step0']").waitFor();
  await page.waitForTimeout(1500);

  // Step0
  await shot(page, parent, "step0-folders");
  await page.click("#root-dir-btn");
  await page.locator(".sF-modalContainer, #sF-dirWindow, .modal.show").first().waitFor();
  await page.waitForTimeout(800);
  await shot(page, parent, "step0-picker", { viewport: true });
  await page.keyboard.press("Escape");
  await page.waitForTimeout(500);

  // オプション（歯車）
  await page.locator("a.nav-link").filter({ has: page.locator("i, svg") }).last().click();
  await page.waitForTimeout(500);
  await shot(page, parent, "options");

  // Step1: 評定ワークシート形式
  await openTab(page, "step1");
  await shot(page, parent, "step1-worksheet-empty");

  await setPath(page, "worksheet-1", `${moodle}/1回目/評定ワークシート.csv`);
  await setPath(page, "submissions-1", `${moodle}/1回目/提出ファイル`);
  await setPath(page, "worksheet-2", `${moodle}/再提出/評定ワークシート.csv`);
  // 再提出のフォルダを選ばずに取り込むと止まる（エラー表示の例）
  await page.click("#step1-import-btn");
  await page.locator(".sweet-alert").waitFor();
  await page.waitForTimeout(500);
  await shot(page, parent, "step1-error-pair", { viewport: true });
  await closeAlert(page);

  await setPath(page, "submissions-2", `${moodle}/再提出/提出ファイル`);
  await shot(page, parent, "step1-worksheet-filled");
  await page.click("#step1-import-btn");
  await page.locator(".modal.show", { hasText: "取り込みの確認" }).waitFor();
  await page.waitForTimeout(500);
  await shot(page, parent, "step1-import-confirm", { viewport: true });
  await page.click("#step1-import-confirm");
  await page.locator(".modal.show", { hasText: "取り込みました" }).waitFor({ timeout: 60000 });
  await page.waitForTimeout(500);
  await shot(page, parent, "step1-import-done", { viewport: true });
  await closeModal(page);

  await page.click("#step1-students-verify");
  await page.locator(".modal.show").waitFor({ timeout: 120000 });
  await page.waitForTimeout(500);
  await shot(page, parent, "step1-verify", { viewport: true });
  await closeModal(page);

  await page.click("#step1-faculty-verify");
  await page.locator(".modal.show").waitFor({ timeout: 120000 });
  await page.waitForTimeout(500);
  await closeModal(page);

  // 旧形式（補足用）
  await page.check("input[name='step1-student-format'][value='legacy']");
  await page.waitForTimeout(500);
  await shot(page, parent, "step1-legacy");
  await page.check("input[name='step1-student-format'][value='worksheet']");

  // Step2
  await openTab(page, "step2");
  await checkAll(page, "step2");
  await shot(page, parent, "step2-checklist");
  await runStep(page, "step2");
  await shot(page, parent, "step2-result");

  // Step3
  await openTab(page, "step3");
  await openPanel(page, "#change-xlsx-txt");
  await checkAll(page, "step3");
  await shot(page, parent, "step3-before");
  await runStep(page, "step3");
  await shot(page, parent, "step3-result");

  // Step4
  await openTab(page, "step4");
  await openPanel(page, "#gakuen-xlsx-txt");
  await checkAll(page, "step4");
  await shot(page, parent, "step4-before");
  await runStep(page, "step4");
  await shot(page, parent, "step4-result");

  // ブラウザに保存された入力値の復元: 同じブラウザで別のプロジェクトを開くと、
  // Step0 のフォルダはどちらになるか
  await stopApp(proc);
  ({ proc, parent } = await startApp("matching27"));
  await waitForServer();
  await page.goto(`http://127.0.0.1:${PORT}/`);
  await page.waitForTimeout(3000);
  const root = await page.inputValue("#root-dir-txt");
  console.log("RESTORE CHECK root-dir after reopening with matching27:", root.endsWith("matching27") ? "matching27 (project.yml wins)" : `${root} (restored value wins)`);
  await openTab(page, "step1");
  const ws2 = await page.inputValue("#worksheet-2-txt");
  console.log("RESTORE CHECK worksheet-2 after reopening:", ws2 === "" ? "empty (not restored)" : `${ws2} (restored)`);
} finally {
  await browser.close();
  await stopApp(proc);
}
