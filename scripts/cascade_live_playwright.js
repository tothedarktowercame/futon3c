#!/usr/bin/env node
"use strict";

const { chromium } = require("playwright");

const URL = process.env.CASCADE_LIVE_URL ||
  "https://zone.hyperreal.enterprises/wip/cascade-live.html";

function assert(condition, message) {
  if (!condition) throw new Error(message);
}

async function contains(locator, text) {
  const content = await locator.textContent();
  assert(content && content.includes(text), `${locator}: missing ${text}`);
}

(async () => {
  const browser = await chromium.launch({ headless: true });
  const page = await browser.newPage({ viewport: { width: 1440, height: 1000 } });
  const errors = [];
  page.on("pageerror", error => errors.push(String(error)));
  await page.goto(URL, { waitUntil: "networkidle" });

  await page.locator('a[href="#cascade-registry"]').first().click();
  assert(await page.locator("#cascade-registry").isVisible(), "registry card is not visible");
  await contains(page.locator("#cascade-registry"), "3 halls");
  await contains(page.locator("#registry-hall-war-machine"), "War Machine");
  await contains(page.locator("#registry-hall-futon"), "FUTON");
  await contains(page.locator("#registry-hall-triangle-cubed"), "Triangle Cubed");

  await page.locator('a[href="#registry-room-wm-hazel-alignment"]').first().click();
  assert(await page.locator("#registry-room-wm-hazel-alignment").isVisible(), "WM room is not visible");
  await contains(page.locator("#wm-authoritative-status"), "nonconformant");
  await contains(page.locator("#wm-authoritative-status"),
    "wm-residual/missing-concrete-three-layer-denominator");

  await page.locator('a[href="#cascade-specification-transformations"]').first().click();
  assert(await page.locator("#cascade-specification-transformations").isVisible(),
    "transformation browser is not visible");
  const transition = page.locator('[id^="registry-transformation-"]').first();
  await contains(transition, "Preserved claims");
  await contains(transition, "Changed claims");
  await contains(transition, "Invalidated claims");

  await page.locator('a[href="#cascade-demo-proposal"]').first().click();
  await contains(page.locator("#cascade-demo-proposal"), "proposal-cannot-declare-completion");
  await page.locator('a[href="#cascade-demo-admission"]').first().click();
  await contains(page.locator("#cascade-demo-admission"), "missing-beneficiary");
  await contains(page.locator("#cascade-demo-admission"), "missing-causal-mechanism");
  await page.locator('a[href="#cascade-demo-counterfactual"]').first().click();
  await contains(page.locator("#cascade-demo-counterfactual"), "without observation");

  const body = await page.locator("body").textContent();
  assert(body.includes("Dallas"), "Dallas trace missing");
  assert(body.includes("PaperPrinter"), "PaperPrinter trace missing");
  assert(errors.length === 0, `page errors: ${errors.join("; ")}`);
  await browser.close();
  console.log(`CASCADE LIVE PLAYWRIGHT OK url=${URL} moves=5 page-errors=0`);
})().catch(error => {
  console.error(error.stack || String(error));
  process.exit(1);
});
