// Comet: the channels that the client opens and closes
"use strict";
const { test, expect } = require("@playwright/test");
const { open, collectGarbage } = require("./helpers");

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

test("a second reader does not receive the old messages", async ({ page }) => {
  const [one, two] = [page.locator("#reader-1"), page.locator("#reader-2")];
  await open(page, "/comet");
  await page.click("#read-process-channel");
  await expect(one).toHaveText("0");
  await page.click("#tick");
  await expect(one).toHaveText("1");
  await page.click("#read-process-channel");
  await expect(two).toHaveText("0");
  await page.click("#tick");
  await expect(one).toHaveText("2");
  await expect(two).toHaveText("1");
});

test("the messages read are not kept", async ({ page, browserName }) => {
  test.skip(browserName !== "chromium", "needs the garbage collector");
  const client = await page.context().newCDPSession(page);
  const heap = async () => {
    await client.send("HeapProfiler.collectGarbage");
    return (await client.send("Runtime.getHeapUsage")).usedSize;
  };
  await open(page, "/comet");
  await page.click("#read-process-channel");
  await expect(page.locator("#reader-1")).toHaveText("0");
  const before = await heap();
  // 5 MB each time
  for (const count of ["50", "100"]) {
    await page.click("#large-ticks");
    await expect(page.locator("#reader-1")).toHaveText(count);
  }
  await expect.poll(async () => (await heap()) - before).toBeLessThan(2e6);
});

test("each reader of an external channel receives its history", async ({
  page,
}) => {
  const [one, two] = [page.locator("#reader-1"), page.locator("#reader-2")];
  await open(page, "/comet");
  const sent = page.waitForResponse((r) => r.request().method() === "POST");
  await page.click("#large-ticks");
  await sent;
  await page.click("#read-external-channel");
  await expect(one).toHaveText("2");
  await page.click("#tick");
  await expect(one).toHaveText("3");
  await page.click("#read-external-channel");
  await expect(two).toHaveText("2");
  await page.click("#tick");
  await expect(two).toHaveText("3");
  await expect(one).toHaveText("4");
});

// The channels of the client process that [page] closes from now on: a list for
// each request
const closedChannels = (page) => {
  const requests = [];
  page.on("request", (request) => {
    if (!isComet(request)) return;
    const commands = decodeURIComponent(request.postData());
    const closed = commands.match(/\[1,"clientprocess:[^"]*"\]/g);
    if (closed) requests.push(closed);
  });
  return requests;
};

test("the stream of a channel that is full ends", async ({ page }) => {
  await open(page, "/comet");
  // It keeps two messages at most
  const sent = page.waitForResponse((r) => r.request().method() === "POST");
  await page.click("#large-ticks");
  await sent;
  await page.click("#read-small-channel");
  await expect(page.locator("#small")).toHaveText("full, then end");
});

test("close a channel that has two readers", async ({ page }) => {
  const closed = closedChannels(page);
  const [one, two] = [page.locator("#reader-1"), page.locator("#reader-2")];
  await open(page, "/comet");
  for (const reader of [one, two]) {
    await page.click("#read-process-channel");
    await expect(reader).toHaveText("0");
  }
  await page.click("#tick");
  for (const reader of [one, two]) await expect(reader).toHaveText("1");
  await page.click("#close-first-reader");
  await expect(one).toHaveText("end");
  await page.click("#tick");
  await expect(two).toHaveText("2");
  expect(closed).toHaveLength(0);
  await page.click("#close-first-reader");
  await expect(two).toHaveText("end");
  await expect.poll(() => closed.flat()).toHaveLength(1);
});

test("a second page that opens several channels", async ({ page }) => {
  const title = page.locator("#title");
  await open(page, "/react-values");
  await page.click("#to-comet");
  await expect(title).toHaveText("comet");
  await page.click("#to-react-values");
  await expect(title).toHaveText("react-values");
  await page.click("#tick");
  for (const id of ["#event", "#signal"])
    await expect(page.locator(id)).toHaveText("x");
  // The client waits for the next message. Two handlers would send dozens of
  // requests.
  let requests = 0;
  page.on("request", (request) => {
    if (isComet(request)) requests++;
  });
  await page.waitForTimeout(500);
  expect(requests).toBeLessThan(10);
});

test("a new channel with the same name", async ({ page }) => {
  const [one, two] = [page.locator("#reader-1"), page.locator("#reader-2")];
  await open(page, "/comet");
  await page.click("#read-named-channel");
  await expect(one).toHaveText("0");
  await page.click("#tick");
  await expect(one).toHaveText("1");
  await page.click("#replace-named-channel");
  await expect(page.locator("#replaced")).toHaveText("yes");
  // Before the client knows the new one
  await page.click("#tick");
  await expect(one).toHaveText("2");
  await page.click("#read-named-channel");
  await expect(two).toHaveText("1");
  await page.click("#tick");
  await expect(two).toHaveText("2");
});

test("close a channel when the server has created another one with the same name", async ({
  page,
}) => {
  const reader = page.locator("#reader-1");
  await open(page, "/comet");
  await page.click("#read-named-channel");
  await expect(reader).toHaveText("0");
  await page.click("#tick");
  await expect(reader).toHaveText("1");
  await page.click("#replace-named-channel");
  await expect(page.locator("#replaced")).toHaveText("yes");
  const answer = page.waitForResponse((r) => isComet(r.request()));
  await page.click("#close-first-reader");
  await answer;
  await expect(reader).toHaveText("end");
  await page.click("#read-named-channel");
  await expect(reader).toHaveText("0");
  await page.click("#tick");
  await expect(reader).toHaveText("1");
});

test("close several channels with one request", async ({ page }) => {
  const closed = closedChannels(page);
  await open(page, "/comet");
  await page.click("#read-process-channel");
  await expect(page.locator("#reader-1")).toHaveText("0");
  await page.click("#read-named-channel");
  await expect(page.locator("#reader-2")).toHaveText("0");
  await page.click("#close-readers");
  await expect.poll(() => closed.flat()).toHaveLength(2);
  expect(closed).toHaveLength(1);
});

test("React values that a page uses", async ({ page, browserName }) => {
  test.skip(browserName !== "chromium", "needs the garbage collector");
  // Not the first page: the program keeps its values
  await open(page, "/comet");
  await page.click("#to-react-values");
  await expect(page.locator("#title")).toHaveText("react-values");
  for (let i = 0; i < 3; i++) {
    await collectGarbage(page);
    // The browser reports later what it has collected
    await page.waitForTimeout(100);
  }
  await page.click("#tick");
  for (const id of ["#event", "#signal"])
    await expect(page.locator(id)).toHaveText("x");
});

test("React values of a page that the user has left", async ({
  page,
  browserName,
}) => {
  test.skip(browserName !== "chromium", "needs the garbage collector");
  const title = page.locator("#title");
  const closed = closedChannels(page);
  await open(page, "/comet");
  for (let i = 0; i < 3; i++) {
    await page.click("#to-react-values");
    await expect(title).toHaveText("react-values");
    await page.click("#tick");
    await expect(page.locator("#event")).toHaveText("x");
    await page.click("#to-comet");
    await expect(title).toHaveText("comet");
  }
  // One channel for the event and one for the signal, at each visit
  await expect
    .poll(async () => {
      await collectGarbage(page);
      return closed.flat().length;
    })
    .toBe(6);
  // The next visit receives the messages
  await page.click("#to-react-values");
  await expect(title).toHaveText("react-values");
  await page.click("#tick");
  await expect(page.locator("#event")).toHaveText("x");
});
