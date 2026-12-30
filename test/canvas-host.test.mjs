// Exercise the real sandbox bridge without launching a browser.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";
import {MessageChannel} from "node:worker_threads";
import {sandbox} from "./canvas-sandbox.mjs";

const html = readFileSync(new URL("../canvas/host.html", import.meta.url), "utf8");
const source = html.slice(html.indexOf("<script>")+8, html.lastIndexOf("</script>"));

test("the read-only state revision follows the exact snapshot given to watchers", async t => {
  const window = {};
  let host;
  const parent = {postMessage(type, origin, [port]) {
    host = port;
    t.after(() => port.close());
  }};
  runInNewContext(source.split("(async function host()")[0] + "\ninstall({n:1}, 4, true)", {
    window, parent, MessageChannel, structuredClone, addEventListener() {}
  });
  assert.equal(window.gptel.chatAvailable, true);
  const state = window.gptel.state;
  assert.throws(() => { state.revision = 100; }, TypeError);
  const snapshots = [];
  const updated = new Promise(resolve => state.watch(({n}) => {
    snapshots.push([n, state.revision]);
    if (n === 3) resolve();
  }));
  host.postMessage({type:"state", revision:5, state:{n:2}});
  host.postMessage({type:"state", revision:4, state:{n:1}});
  host.postMessage({type:"state", revision:6, state:{n:3}});
  await updated;
  assert.deepEqual(snapshots, [[1,4],[2,5],[3,6]]);
});

test("chat calls require a fresh user gesture even with confirmations disabled", async t => {
  const window = {}, listeners = {}, timers = [];
  let host;
  const parent = {postMessage(type, origin, [port]) {
    host = port;
    t.after(() => port.close());
  }};
  runInNewContext(source.split("(async function host()")[0] + "\ninstall({}, 0, true)", {
    window, parent, MessageChannel, structuredClone, setTimeout:fn=>timers.push(fn),
    addEventListener(type, fn) { listeners[type] = fn; }
  });
  const send = () => window.gptel.call("chat.send", {message:"Question"});
  await assert.rejects(send(), /chat control/);
  listeners.click({isTrusted:false});
  await assert.rejects(send(), /chat control/);
  listeners.keydown({isTrusted:true,type:"keydown",key:"Enter"});
  const received = new Promise(resolve => { host.onmessage = ({data})=>resolve(data); });
  const first = send();
  await assert.rejects(send(), /chat control/);
  const request = await received;
  assert.equal(request.name,"chat.send");
  host.postMessage({id:request.id,result:{submitted:true}});
  assert.deepEqual(await first,{submitted:true});
  listeners.click({isTrusted:true});
  timers.forEach(fn=>fn());
  await assert.rejects(window.gptel.call("chat.draft",{}), /chat control/);
});

test("the first registration publishes all synchronous controls, with later changes in a new batch", async () => {
  const {window:{gptel}, messages} = sandbox();
  for (const name of ["board.stroke","board.arrow","board.handwrite","board.inspect"])
    gptel.action(name, "Initial", () => name);
  gptel.action("board.inspect","Read marks", () => "ready");
  await Promise.resolve();
  assert.equal(messages.length, 1);
  const first = messages.shift();
  assert.equal(first.type, "register");
  assert.deepEqual(first.actions.map(action => action.name),
    ["board.stroke","board.arrow","board.handwrite","board.inspect"]);
  assert.equal(first.actions.at(-1).description, "Read marks");
  assert.equal(await gptel.call("board.inspect"), "ready");
  gptel.action("board.undo","Undo", () => {});
  await Promise.resolve();
  assert.deepEqual(messages, [{type:"register",actions:[{name:"board.undo",description:"Undo"}]}]);
});

test("reconnect polls the same embedded view without repeating a delivered action", async () => {
  const frame = {contentWindow:{}};
  const status = {append(button) { this.button = button; }};
  const location = {hash:"#ink.test-only-browser-key.17"};
  const history = {replaceState(state, title, url) {
    this.state = state;
    location.hash = url.slice(1);
  }};
  const document = {
    querySelector(selector) { return selector === "iframe" ? frame : status; },
    createElement() { return {}; },
    hasFocus() { return true; }
  };
  const listeners = {}, calls = [], timers = [], messages = [];
  const fetch = async (path, options) => {
    const request = JSON.parse(options.body);
    calls.push(request);
    assert.equal(options.headers["X-Canvas-Key"], "test-only-browser-key");
    if (calls.length === 3)
      return {ok:false, status:400, json:async () => ({error:"offline"})};
    const result = calls.length === 1
      ? {version:1, title:"Ink", state:{}, revision:0, html:"<p>Ready</p>"}
      : calls.length === 2 ? {request:{id:5, name:"draw", args:{}}} : {};
    return {ok:true, json:async () => ({result})};
  };
  await runInNewContext(source, {
    document, location, history, sessionStorage:new MapStorage(), fetch,
    addEventListener(type, fn) { listeners[type] = fn; },
    removeEventListener() {}, crypto:{randomUUID:() => "fresh-client"},
    setTimeout(fn) { timers.push(fn); }
  });
  assert.equal(location.hash, "#ink");
  assert.ok(!frame.srcdoc.includes("test-only-browser-key"));
  const port = {postMessage(message) { messages.push(message); }};
  listeners.message({source:frame.contentWindow, origin:"null", data:"connect", ports:[port]});
  const actions = [{name:"draw",description:"Draw"}, {name:"inspect",description:"Inspect"}];
  await port.onmessage({data:{type:"register",actions}});
  await timers.shift()();
  assert.deepEqual(calls[1].actions, actions);
  await port.onmessage({data:{type:"register",actions:[{name:"draw",description:"Draw lines"}]}});
  assert.equal(messages.length, 1);
  await timers.shift()();
  assert.deepEqual(calls[2].actions, [{name:"draw",description:"Draw lines"}, actions[1]]);
  assert.equal(status.button.textContent, "Retry connection");
  assert.equal(timers.length, 0);
  status.button.onclick();
  await new Promise(resolve => setImmediate(resolve));
  assert.equal(status.textContent, "");
  assert.equal(timers.length, 1);
  assert.deepEqual(calls.map(x => x.method), ["load","poll","poll","poll"]);
  assert.ok(calls.slice(1).every(x => x.view === "17" && x.client === "fresh-client"));
  assert.equal(messages.length, 1);
});

class MapStorage extends Map {
  setItem(k,v) { this.set(k,v); }
  getItem(k) { return this.get(k); }
}
