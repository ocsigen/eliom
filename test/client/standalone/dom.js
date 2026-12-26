// What building an Eliom node uses, on top of ../stub.js.
"use strict";
const createElement = document.createElement;
document.createElement = (tagName) => {
  const elt = createElement(tagName);
  elt.attributes = {};
  elt.setAttribute = (name, value) => {
    elt.attributes[name] = value;
  };
  return elt;
};
document.createEvent = () => ({ initEvent() {} });
