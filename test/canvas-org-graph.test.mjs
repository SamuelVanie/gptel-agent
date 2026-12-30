// Run with node --test test/canvas-org-graph.test.mjs. No browser, Org files or model required.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";

const html = readFileSync(new URL("../canvas/org-graph.html", import.meta.url), "utf8");
const script = html.split("<script>")[1].split("</script>")[0];
const first = {id:"__proto__", title:"<img src=x onerror=alert()>", todo:"TODO", depends:["B"], x:0, y:0};
const second = {id:"B", title:"Review", todo:"NEXT", depends:[], x:250, y:0};
const initial = {generation:4, nodes:[first, second]};

function graph(reply = () => ({applied:false}), start = initial) {
  const calls = [], elements = new Map(), listeners = {};
  function element() {
    return {
      value:"", style:{}, children:[], clientWidth:640, classList:{toggle(){},add(){},remove(){}},
      replaceChildren() { this.children = []; },
      append(...nodes) { this.children.push(...nodes); },
      setAttribute(key, value) { this[key] = value; },
      set innerHTML(_) { assert.fail("Org text must not be interpreted as HTML"); },
      setPointerCapture() {},
      getBoundingClientRect() { return {left:20, top:50, right:660, bottom:500}; }
    };
  }
  function $(selector) {
    if (!elements.has(selector)) elements.set(selector, element());
    return elements.get(selector);
  }
  const document = {
    querySelector:$, createElement:element, createElementNS:element,
    addEventListener(name, fn) { listeners[name] = fn; }
  };
  let publish;
  const gptel = {
    state:{watch(fn) { publish = fn; fn(structuredClone(start)); }},
    call(name, args) {
      calls.push([name, structuredClone(args)]);
      return reply();
    }
  };
  runInNewContext(script, {document, gptel, addEventListener() {}});
  const submit = () => $("form").onsubmit({preventDefault() {}});
  return {$, calls, publish, submit, listeners};
}

const pointer = (clientX, clientY) => ({pointerId:1, button:0, clientX, clientY});

test("an empty launch waits for Emacs to publish the confirmed selection", () => {
  const {$, publish, calls} = graph(undefined, {});
  assert.equal($("#cards").children.length, 0);
  publish(initial);
  assert.equal($("#cards").children.length, 2);
  assert.deepEqual(calls, []);
});

test("selected Org titles stay plain text and approved positions survive renders", () => {
  const {$, calls, publish} = graph();
  const a = $("#cards").children[0];
  assert.equal(a.children[1].textContent, first.title);
  assert.equal(a.style.left, "0px");
  assert.equal($("#arrows").children.length, 1);
  assert.equal($("form button").textContent, "Remove dependency");
  publish({generation:5, nodes:[{...first, x:423, y:600, depends:[]}, second]});
  assert.equal($("#cards").children[0].style.top, "600px");
  assert.equal($("#arrows").children.length, 0);
  assert.deepEqual(calls, []);
});

test("a saved move preserves other grid positions unless they overlap", () => {
  const {$, publish} = graph();
  const nodes = [first, second].map(({x,y,...node}) => node);
  publish({generation:5, nodes});
  const original = $("#cards").children[1].style;
  publish({generation:6, nodes:[{...first,x:10,y:250},nodes[1]]});
  assert.deepEqual($("#cards").children[1].style, original);
  publish({generation:7, nodes:[{...first,x:parseInt(original.left),y:parseInt(original.top)},nodes[1]]});
  assert.notDeepEqual($("#cards").children[1].style, original);
});

test("dropping a task on its prerequisite sends only IDs and the displayed generation", async () => {
  const {$, calls} = graph();
  const a = $("#cards").children[0];
  a.onpointerdown(pointer(80, 90));
  a.onpointermove(pointer(300, 90));
  await a.onpointerup(pointer(300, 90));
  assert.deepEqual(calls, [["org.dependency", {from:first.id, to:"B", generation:4}]]);
  assert.match($("output").textContent, /declined/);
  assert.equal($("#arrows").children.length, 1);
  assert.equal(a.style.transform, "");
});

test("moving into blank space preserves the grab offset and awaits approved positions", async () => {
  const {$, calls, submit, publish} = graph(() => ({applied:true}));
  const a = $("#cards").children[0];
  a.onpointerdown(pointer(80, 90));
  await a.onpointerup(pointer(180.4, 289.8));
  assert.deepEqual(calls, [["org.position", {id:first.id, x:100, y:200, generation:4}]]);
  assert.equal(a.style.left, "0px");
  assert.equal(a.style.transform, "");
  await submit();
  assert.equal(calls.length, 1);
  publish({generation:5, nodes:[{...first,x:100,y:200}, second]});
  assert.equal($("#cards").children[0].style.left, "100px");
  assert.equal($("form button").disabled, false);
});

test("a new snapshot, Escape, pointer cancellation and simple clicks never submit a drag", () => {
  const {$, publish, listeners, calls} = graph();
  const a = $("#cards").children[0];
  for (const cancel of [
    () => listeners.keydown({key:"Escape"}),
    () => a.onpointercancel(pointer(300, 90)),
    () => publish({...initial,generation:5})
  ]) {
    a.onpointerdown(pointer(80, 90));
    a.onpointermove(pointer(300, 90));
    cancel();
    a.onpointerup(pointer(300, 90));
    assert.equal(a.style.transform, "");
  }
  const b = $("#cards").children[1];
  b.onpointerdown(pointer(300, 90));
  b.onpointerup(pointer(301, 90));
  b.onclick();
  assert.equal($("#from").value, "B");
  assert.deepEqual(calls, []);
});

test("keyboard controls reject self-links and remain locked across a concurrent state update", async () => {
  let finish;
  const {$, submit, publish, calls} = graph(() => new Promise(resolve => { finish = resolve; }));
  $("#to").value = first.id;
  $("#to").onchange();
  await submit();
  assert.deepEqual(calls, []);
  $("#from").value = "B";
  $("#from").onchange();
  assert.equal($("form button").textContent, "Add dependency");
  const pending = submit();
  publish({generation:5, nodes:[first,{...second,depends:[first.id]}]});
  assert.equal($("form button").disabled, true);
  await submit();
  finish({applied:true});
  await pending;
  assert.deepEqual(calls, [["org.dependency", {from:"B", to:first.id, generation:4}]]);
  assert.equal($("form button").textContent, "Remove dependency");
  assert.equal($("form button").disabled, false);
});

test("stale Org errors leave the last confirmed graph in place and never retry", async () => {
  const {$, submit, calls} = graph(() => Promise.reject(Error("Stale Org heading")));
  await submit();
  assert.match($("output").textContent, /Stale Org heading/);
  assert.equal($("#arrows").children.length, 1);
  assert.equal($("form button").disabled, false);
  assert.equal(calls.length, 1);
});
