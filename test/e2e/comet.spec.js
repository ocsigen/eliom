// Comet: the channels that the client opens and closes
"use strict";
const { test, expect } = require("@playwright/test");
const { open } = require("./helpers");

// Whether the request [request] is about the channels
const isComet = (request) =>
  (request.postData() ?? "").includes("comet_request");

test("a channel of the site after the last one is closed", async ({ page }) => {
  await open(page, "/comet");
  await page.click("#read-bus");
  await expect(page.locator("#bus")).toHaveText("0");
  await page.click("#write-bus");
  await expect(page.locator("#bus")).toHaveText("1");
  await page.click("#close-bus");
  // Ends the request that waits for the messages of the bus
  const answer = page.waitForResponse((r) => isComet(r.request()));
  await page.click("#write-bus");
  await answer;
  await page.click("#read-site-channel");
  await expect(page.locator("#site-channel")).toHaveText("0");
  await page.click("#tick");
  await expect(page.locator("#site-channel")).toHaveText("1");
});

test("a channel of the site after the last one is closed between two requests", async ({
  page,
}) => {
  await open(page, "/comet");
  await page.click("#wait-between-requests");
  await page.click("#read-bus");
  await expect(page.locator("#bus")).toHaveText("0");
  await page.click("#close-bus");
  // The time of the next request
  await page.waitForTimeout(1500);
  await page.click("#read-site-channel");
  await expect(page.locator("#site-channel")).toHaveText("0");
  await page.click("#tick");
  await expect(page.locator("#site-channel")).toHaveText("1");
});
