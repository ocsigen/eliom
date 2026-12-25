// An XMLHttpRequest that prints its use, and gets an answer without network.
"use strict";
const answers = {
  "/created": { status: 201, responseText: "created" },
  "/missing": { status: 404, responseText: "" },
  "/empty": { status: 204, responseText: "" },
};

// Its content can be read at once. Bytes that are not UTF-8 are escaped.
globalThis.Blob = class {
  constructor(parts) {
    this.bytes = Buffer.concat(parts.map((part) => Buffer.from(part)));
  }
  toJSON() {
    const text = this.bytes.toString();
    return Buffer.from(text).equals(this.bytes)
      ? text
      : `bytes ${this.bytes.toString("hex")}`;
  }
};

globalThis.XMLHttpRequest = class {
  open(method, url) {
    console.log(`${method} ${url}`);
    this.responseURL = url;
  }
  setRequestHeader(name, value) {
    // The values of the headers of Eliom depend on the test environment
    const shown = name.startsWith("X-Eliom") ? "" : `: ${value}`;
    console.log(`request header ${name}${shown}`);
  }
  getResponseHeader(name) {
    console.log(`response header ${name}`);
    return null;
  }
  send(body) {
    if (body !== null) console.log(`body ${JSON.stringify(body)}`);
    const answer = answers[new URL(this.responseURL).pathname] ?? {
      status: 200,
      responseText: "data",
    };
    Object.assign(this, { readyState: 4, ...answer });
    this.onreadystatechange();
  }
};
