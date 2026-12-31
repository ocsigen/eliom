// An XMLHttpRequest that prints its use, and gets an answer without network.
"use strict";
const answers = {
  "/created": { status: 201, responseText: "created" },
  "/missing": { status: 404, responseText: "" },
  "/empty": { status: 204, responseText: "" },
  "/moved": { status: 204, location: "http://eliom-test:8080/api" },
  "/moved-unknown": { status: 204, location: "http://other_host/api" },
  "/moved-port": { status: 204, location: "http://eliom-test:3000/api" },
  "/moved-away": { status: 204, location: "http://api.example/api" },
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
    this.responseURL = new URL(url, location.href).href;
  }
  setRequestHeader(name, value) {
    // The values of the headers of Eliom depend on the test environment
    const shown = name.startsWith("X-Eliom") ? "" : `: ${value}`;
    console.log(`request header ${name}${shown}`);
  }
  getResponseHeader(name) {
    console.log(`response header ${name}`);
    return (name === "X-Eliom-Location-Full" && this.location) || null;
  }
  send(body) {
    if (body !== null) console.log(`body ${JSON.stringify(body)}`);
    const answer = answers[new URL(this.responseURL).pathname] ?? {
      status: 200,
      responseText: "data",
    };
    this.location = undefined;
    Object.assign(this, { readyState: 4, ...answer });
    this.onreadystatechange();
  }
};
