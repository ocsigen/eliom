// Client and server: server functions, a bus, React events and signals of the
// server, and the state of the tabs and of the session.
"use strict";
const { test, expect } = require("@playwright/test");
const { open, failingPage, collectGarbage } = require("./helpers");

// The bus and the counter of the server are shared by the tests
test.describe.configure({ mode: "serial" });

// Clicks the button [id] of the page, which shows the result of its action
async function run(page, id, result) {
  await page.click(`#${id}`);
  await expect(page.locator(`#${id}-result`)).toHaveText(result);
}

test("server function", async ({ page }) => {
  await open(page, "/client-server");
  await run(page, "double", "42");
});

test("exception in a server function", async ({ page }) => {
  await open(page, "/client-server");
  await run(page, "fail", "exception on the server");
});

test("server function returning a client value", async ({ page }) => {
  await open(page, "/client-server");
  await run(page, "client-value", "made by a client value");
});

// [f a b] runs with the page of the application open in two browsers
async function inTwoBrowsers(browser, f) {
  const contexts = [await browser.newContext(), await browser.newContext()];
  try {
    const pages = await Promise.all(contexts.map((c) => c.newPage()));
    for (const page of pages) await open(page, "/client-server");
    await f(...pages);
  } finally {
    for (const context of contexts) await context.close();
  }
}

test("bus between two browsers", async ({ browser }) => {
  await inTwoBrowsers(browser, async (a, b) => {
    await run(a, "bus-write", "sent");
    await expect(b.locator("#bus")).toHaveText("on the bus");
  });
});

test("signal of the server in two browsers", async ({ browser }) => {
  await inTwoBrowsers(browser, async (a, b) => {
    const counter = b.locator("#counter-down");
    await expect(counter).toHaveText(/^\d+$/);
    const before = Number(await counter.textContent());
    for (const page of [a, b]) await collectGarbage(page);
    await run(a, "increment", "sent");
    // The tests in other browsers can increment the counter too
    await expect
      .poll(async () => Number(await counter.textContent()))
      .toBeGreaterThan(before);
  });
});

test("a user who refuses to leave the page still gets the events", async ({
  browser,
}) => {
  await inTwoBrowsers(browser, async (a, b) => {
    const counter = b.locator("#counter-down");
    await expect(counter).toHaveText(/^\d+$/);
    await run(b, "ask", "will ask");
    await Promise.all([
      b.waitForEvent("dialog").then((dialog) => dialog.dismiss()),
      b.click("#to-main"),
    ]);
    // The request that waits for the first event was sent before the refusal
    for (let i = 0; i < 2; i++) {
      const before = Number(await counter.textContent());
      await run(a, "increment", "sent");
      await expect
        .poll(async () => Number(await counter.textContent()))
        .toBeGreaterThan(before);
    }
  });
});

test("a client value that fails in an answer does not stop the events", async ({
  browser,
}) => {
  await inTwoBrowsers(browser, async (a, b) => {
    const counter = b.locator("#counter-down");
    await expect(counter).toHaveText(/^\d+$/);
    // The caller gets the error
    await run(b, "failing-client-value", /on purpose/);
    // The request that waits for the first event was sent before the error
    for (let i = 0; i < 2; i++) {
      const before = Number(await counter.textContent());
      await run(a, "increment", "sent");
      await expect
        .poll(async () => Number(await counter.textContent()))
        .toBeGreaterThan(before);
    }
  });
});

for (const id of ["failing-node", "failing-before-node"])
  test(`an error in an answer does not break the next one (${id})`, async ({
    page,
  }) => {
    await open(page, "/client-server");
    await run(page, id, /on purpose/);
    await run(page, "double", "42");
    await expect(page.locator("#title")).toHaveText("client-server");
  });

test("a client value that fails in the first page does not stop the events", async ({
  browser,
}) => {
  await inTwoBrowsers(browser, async (a, b) => {
    await failingPage(b);
    // Until the client listens to the bus
    await expect(async () => {
      await run(a, "bus-write", "sent");
      await expect(b.locator("#bus")).toHaveText("on the bus", { timeout: 500 });
    }).toPass({ timeout: 10000 });
  });
});

// The page that receives the signal is not displayed any more
test("signal of the server that changes the URL", async ({ browser }) => {
  await inTwoBrowsers(browser, async (a, b) => {
    await b.click("#to-listening");
    await expect(b.locator("#title")).toHaveText("listening");
    await b.click("#to-main");
    await expect(b.locator("#title")).toHaveText("main");
    await collectGarbage(b);
    await run(a, "increment", "sent");
    await expect(b).toHaveURL(/\/two$/);
  });
});

test("event sent up to the server", async ({ page }) => {
  await open(page, "/client-server");
  await run(page, "up", "sent");
  await page.reload();
  await expect(page.locator("#last-up")).toHaveText("sent up");
});

// An action answers without content (204)
test("action of the server", async ({ page }) => {
  await open(page, "/client-server");
  await run(page, "action", "done");
});

test("state of the tabs and of the session", async ({ context }) => {
  const [one, two] = [await context.newPage(), await context.newPage()];
  await open(one, "/client-server");
  await open(two, "/client-server");
  await run(one, "count", "tab 1, session 1");
  await run(one, "count", "tab 2, session 2");
  await run(two, "count", "tab 1, session 3");
});

test("services with raw data in the body of the request", async ({ page }) => {
  await open(page, "/client-server");
  await run(page, "put", 'PUT 1, application/json: {"name":"café"}');
  await run(page, "delete", "DELETE 2, no type: ");
});

test("no Eliom header for a host with an underscore", async ({ page }) => {
  let headers;
  await page.route("http://other_host/**", async (route) => {
    headers = await route.request().allHeaders();
    await route.fulfill({
      headers: { "Access-Control-Allow-Origin": "*" },
      contentType: "text/plain",
      body: "other",
    });
  });
  await open(page, "/client-server");
  // The tab now has a cookie
  await run(page, "count", "tab 1, session 1");
  await run(page, "other-host", "other");
  expect(Object.keys(headers).filter((h) => h.startsWith("x-eliom"))).toEqual([]);
});
