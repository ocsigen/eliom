// An XMLHttpRequest that prints its use, and gets an answer without network.
"use strict";
const answers = {
  "/created": { status: 201, responseText: "created" },
  "/missing": { status: 404, responseText: "" },
  "/empty": { status: 204, responseText: "" },
};

globalThis.XMLHttpRequest = class {
  open(method, url) {
    console.log(`${method} ${url}`);
    this.responseURL = url;
  }
  setRequestHeader(name) {
    console.log(`request header ${name}`);
  }
  getResponseHeader(name) {
    console.log(`response header ${name}`);
    return null;
  }
  send() {
    const answer = answers[new URL(this.responseURL).pathname] ?? {
      status: 200,
      responseText: "data",
    };
    Object.assign(this, { readyState: 4, ...answer });
    this.onreadystatechange();
  }
};
