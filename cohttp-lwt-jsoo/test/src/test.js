#!/usr/bin/env node
const assert = require("assert");
const text = "a".repeat(128 * 1024 - 1) + "🌿 café";

// Simulate a browser that only supports responseText.
global.XMLHttpRequest = class {
  open(method, url, async) {
    this.url = url;
    this.async = async;
  }
  send() {
    const finish = () => {
      this.status = this.url.endsWith("/error") ? 0 : 200;
      this.readyState = 4;
      this.responseText = text;
      if (this.onreadystatechange) this.onreadystatechange();
    };
    if (this.async) setTimeout(finish, 0);
    else finish();
  }
  getAllResponseHeaders() {
    return this.url.endsWith("/length") ? "Content-Length: 123\r\n" : "";
  }
};

const tests = require("./cohttp_lwt_jsoo_test.bc.js");

async function main() {
  assert(tests.chunkSizeRejected(0));
  assert(tests.chunkSizeRejected(-1));
  assert(!tests.chunkSizeRejected(1));
  for (const sync of [false, true]) {
    const response = await tests.request(sync, "http://localhost/text");
    assert.deepStrictEqual(response, [200, text, "", ""]);
    const withLength = await tests.request(sync, "http://localhost/length");
    assert.deepStrictEqual(withLength, [200, text, "123", ""]);
    await assert.rejects(
      tests.request(sync, "http://localhost/error"),
      /XMLHttpRequest failed/
    );
  }
}

main().catch(error => {
  console.error(error);
  process.exitCode = 1;
});
