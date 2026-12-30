// Run with `node --test test/canvas-browser.test.mjs` (Node 20+, no dependencies).
// Exercise the inline browser code with no listener, saved apps or model calls.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";
import {MessageChannel} from "node:worker_threads";

function script(name) {
  const html = readFileSync(new URL("../canvas/"+name+".html", import.meta.url), "utf8");
  return html.split("<script>")[1].split("</script>")[0];
}

function connect(t) {
  // Use the same install function injected into the app iframe by the host.
  const source = script("host").split("(async function host()")[0];
  const window = {};
  let revision = 0;
  const parent = {
    postMessage(name, _origin, [port]) {
      assert.equal(name, "connect");
      t.after(() => port.close());
      port.onmessage = ({data}) => {
        assert.equal(data.type, "patch");
        if (revision !== data.revision) {
          port.postMessage({id:data.id, error:"Canvas changed"});
          return;
        }
        port.postMessage({id:data.id, result:{state:data.patch, revision:++revision}});
      };
    }
  };
  runInNewContext(source+"\ninstall({count:0}, 0)", {
    window, parent, MessageChannel, structuredClone, addEventListener() {}
  });
  return window.gptel.state;
}

test("queued object edits keep the revision at which their data was read", async t => {
  const state = connect(t);
  const addOne = () => state.patch({count:state.value.count+1});
  await Promise.all([addOne(), assert.rejects(addOne(), /Canvas changed/)]);
  assert.equal(state.value.count, 1);
  await addOne();
  assert.equal(state.value.count, 2);
});

test("function patches read the latest state after earlier writes settle", async t => {
  const state = connect(t);
  const addOne = () => state.patch(s => ({count:s.count+1}));
  await Promise.all([addOne(), addOne()]);
  assert.equal(state.value.count, 2);
});

test("Whiteboard preserves the next draft while Emacs confirms a submission", async () => {
  const elements = new Map();
  const document = {
    addEventListener() {},
    createElement() { return {style:{}, setAttribute() {}}; },
    querySelector(selector) {
      if (!elements.has(selector)) elements.set(selector, {
        style:{}, append() {}, setAttribute() {}, getContext() { return {clearRect() {}}; }
      });
      return elements.get(selector);
    }
  };
  let acknowledge, sent;
  const gptel = {
    action() {}, state:{watch(fn) { fn({}); }},
    call(name, request) {
      assert.equal(name, "chat.send");
      sent = request;
      return new Promise(resolve => { acknowledge = resolve; });
    }
  };
  runInNewContext(script("whiteboard"), {document, gptel});
  const input = document.querySelector("form input");
  const image = document.querySelector("#image");
  input.value = "First question";
  image.checked = false;
  const pending = elements.get("form").onsubmit({preventDefault() {}});
  await new Promise(resolve => setImmediate(resolve));
  assert.ok(sent.message.endsWith("First question"));
  assert.equal(sent.image, undefined);
  input.value = "Next question";
  image.checked = true;
  acknowledge({submitted:true});
  await pending;
  assert.equal(input.value, "Next question");
  assert.equal(image.checked, true);
  assert.equal(elements.get("form button").disabled, false);
});
