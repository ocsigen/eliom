// The URL of a standalone page has parameters, and an encoded "?" in its
// path.
"use strict";
location.search = "?x=1&__nl_n_a-b.c=3";
location.pathname = "/a%3Fb/page";
const { protocol, host, pathname, search } = location;
location.href = `${protocol}//${host}${pathname}${search}`;
