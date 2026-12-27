// What Eliom nodes and services use, on top of ../stub.js.
"use strict";
const createElement = document.createElement;
document.createElement = (tagName) => {
  const elt = createElement(tagName);
  elt.attributes = {};
  elt.setAttribute = (name, value) => {
    elt.attributes[name] = value;
  };
  // The parts of the URL of a link
  if (tagName === "a")
    for (const part of ["protocol", "hostname", "pathname", "origin"])
      Object.defineProperty(elt, part, {
        get: () => new URL(elt.href, location.href)[part],
      });
  return elt;
};
document.createEvent = () => ({ initEvent() {} });
// A global only since Node.js 19.
globalThis.crypto ??= require("node:crypto").webcrypto;
for (const name of ["pushState", "replaceState"])
  history[name] = (_state, _title, url) =>
    console.log(`${name}: ${url ? String(url) : "same URL"}`);
// For the cursor displayed while a page is loading.
document.body = document.createElement("body");
document.body.style = {};
