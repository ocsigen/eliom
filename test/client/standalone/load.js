// The document is parsed after the execution of the program.
"use strict";
document.documentElement = {
  querySelectorAll: () => [],
  scrollTo() {},
};
document.body.scrollTo = () => {};
globalThis.requestAnimationFrame = (f) => setTimeout(f);
document.addEventListener = (name, handler) => {
  if (name === "DOMContentLoaded") setTimeout(() => handler({ preventDefault() {} }));
};
globalThis.sessionStorage = { getItem: () => null, setItem() {} };
// A page without content, and what displays it.
globalThis.emptyPage = () => {
  const head = Object.assign(document.createElement("head"), { nodeType: 1 });
  return {
    querySelector: () => null,
    querySelectorAll: () => [],
    getElementsByTagName: () => ({ item: () => head }),
    appendChild() {},
    removeChild() {},
  };
};
document.createTextNode = () => ({});
document.replaceChild = () => {};
globalThis.scrollTo = () => {};
let lastState;
for (const name of ["pushState", "replaceState"]) {
  const change = history[name];
  history[name] = (state, title, url) => {
    lastState = state;
    change(state, title, url);
  };
}
// Goes back to an entry that the program created before it was loaded again:
// its state has the id of another session.
globalThis.goBack = (url) => {
  const [tag, [idTag, session, index]] = JSON.parse(lastState);
  const state = JSON.stringify([tag, [idTag, session + 1, index], url]);
  onpopstate({ state, preventDefault() {} });
};
