// The document is parsed after the execution of the program.
"use strict";
document.documentElement = {
  querySelectorAll: () => [],
};
document.addEventListener = (name, handler) => {
  if (name === "DOMContentLoaded") setTimeout(() => handler({ preventDefault() {} }));
};
