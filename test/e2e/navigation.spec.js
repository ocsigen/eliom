// Navigation: the links of the application change the page without loading a
// new document; history and reload work.
"use strict";
const { test, expect } = require("@playwright/test");
const {
  ready,
  open,
  failingPage,
  markDocument,
  sameDocument,
} = require("./helpers");

// Clicks the button of the main page and checks that its counter changes:
// the client program handles the events of the page
async function checkIncrement(page) {
  const counter = page.locator("#counter");
  const before = Number(await counter.textContent());
  await page.click("#increment");
  await expect(counter).toHaveText(String(before + 1));
}

// The page comes from the server through an XHR, and replaces the content of the
// document (Client.set_content); the code of the new page runs at load.
test("the links of the application do not load a document", async ({
  page,
}) => {
  await open(page, "/");
  await expect(page.locator("#onload")).toHaveText("ran at load");
  await markDocument(page);
  await page.click("#to-two");
  await expect(page).toHaveURL(/\/two$/);
  await expect(page.locator("#title")).toHaveText("two");
  await expect(page.locator("#two-onload")).toHaveText("ran at load");
  await page.click("#to-main");
  await expect(page).toHaveURL(/\/$/);
  await expect(page.locator("#onload")).toHaveText("ran at load");
  await checkIncrement(page);
  expect(await sameDocument(page)).toBe(true);
});

test("back and forward", async ({ page }) => {
  await open(page, "/");
  await markDocument(page);
  await page.click("#to-two");
  await expect(page.locator("#title")).toHaveText("two");
  await page.goBack();
  await expect(page).toHaveURL(/\/$/);
  await expect(page.locator("#title")).toHaveText("main");
  expect(await sameDocument(page)).toBe(true);
  await checkIncrement(page);
  await page.goForward();
  await expect(page).toHaveURL(/\/two$/);
  await expect(page.locator("#title")).toHaveText("two");
  expect(await sameDocument(page)).toBe(true);
});

test("the program goes on after an error in the first page", async ({
  page,
}) => {
  await failingPage(page);
  // The onload functions of the modules run
  await ready(page);
  await page.evaluate(() => window.dispatchEvent(new Event("call")));
  await expect(page.locator("#double")).toHaveText("42");
  await markDocument(page);
  await page.evaluate(() => window.dispatchEvent(new Event("answer")));
  await expect(page.locator("#title")).toHaveText("two");
  await expect(page.locator("#two-onload")).toHaveText("ran at load");
  expect(await sameDocument(page)).toBe(true);
});

test("reload loads the page again", async ({ page }) => {
  await open(page, "/");
  await page.click("#to-two");
  await expect(page.locator("#title")).toHaveText("two");
  await markDocument(page);
  await page.reload();
  await expect(page.locator("#title")).toHaveText("two");
  await expect(page.locator("#two-onload")).toHaveText("ran at load");
  expect(await sameDocument(page)).toBe(false);
});

// A general check: the main page opens no Comet channel, unlike os_template
// where an answer of Comet made the page reload itself
test("the page does not reload itself", async ({ page }) => {
  await open(page, "/");
  await expect(page.locator("#onload")).toHaveText("ran at load");
  await markDocument(page);
  await page.waitForTimeout(2000);
  expect(await sameDocument(page)).toBe(true);
});

test("a link to a page outside the application loads it", async ({ page }) => {
  await open(page, "/");
  await markDocument(page);
  await page.click("#to-server");
  await expect(page).toHaveURL(/\/server$/);
  await expect(page.locator("#title")).toHaveText("server");
  expect(await sameDocument(page)).toBe(false);
  await page.goBack();
  await expect(page.locator("#title")).toHaveText("main");
  // Going back loads the main page again: wait for its client program
  await ready(page);
  await checkIncrement(page);
});
