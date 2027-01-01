// Run with node --test test/canvas-plan-review.test.mjs. No Emacs, browser or model required.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";

const html = readFileSync(new URL("../canvas/plan-review.html", import.meta.url), "utf8");
const script = html.split("<script>")[1].split("</script>")[0];
const source = {start:6, lines:["before","<img src=x onerror=alert()>","after"], stale:false};
const one = {id:"S1", title:"Add the option", note:"Keep the old default.", after:[],
  today:"`file.el:7` `my-option` does X.", todayRefs:[{id:"r1", path:"file.el",line:7}],
  proposed:"Add Y because Z.\n```diff\n-old\n+new\n```\nKeep X.",
  related:"=test.el:8= calls X.", relatedRefs:[{id:"r2",path:"test.el",line:8}],
  check:"Verify X.", risk:"Old callers"};
const two = {...one,id:"S2",title:"New file",after:["S1"],today:"`new.el` is new.",todayRefs:[],
  proposed:"#+BEGIN_SRC text\n+example\n#+END_SRC",related:"",relatedRefs:[]};
const initial = {title:"<script>alert(1)</script>",status:"Draft",overview:"Goal",footer:"Verification",
  steps:[one,two,{...two,id:"S3",after:["S1"]}],reviewed:[]};
const settle = () => new Promise(resolve => setImmediate(resolve));

function review(reply = name => name === "plan.excerpt" ? source : {ok:true}, start = initial) {
  function element(tag) {
    const node = {
      tag, value:"", children:[], hidden:tag === "#original", className:"",
      replaceChildren(...items) { this.children = items; },
      append(...items) { this.children.push(...items); },
      get firstChild() { return this.children[0]; },
      set textContent(value) { this.replaceChildren(...(value === "" ? [] : [String(value)])); },
      get textContent() { return this.children.map(child => child.textContent ?? child).join(""); },
      set innerHTML(_) { assert.fail("Handoff and source must remain plain text"); },
      setAttribute(key, value) { this[key] = String(value); },
      classList:{
        add(cls) { node.className += " "+cls; },
        contains(cls) { return node.className.split(" ").includes(cls); }
      },
      scrollIntoView() {}, focus() {}
    };
    return node;
  }
  const elements = new Map(), calls = [];
  function $(selector) {
    if (!elements.has(selector)) elements.set(selector,element(selector));
    return elements.get(selector);
  }
  let publish;
  const gptel = {
    state:{watch(fn) { publish = fn; fn(structuredClone(start)); }},
    call(name,args) {
      calls.push([name,structuredClone(args)]);
      return reply(name,args);
    }
  };
  runInNewContext(script,{gptel,addEventListener() {},document:{querySelector:$,createElement:element}});
  const type = text => { $("textarea").value = text; $("textarea").oninput(); };
  const submit = () => $("#feedback").onsubmit({preventDefault() {}});
  return {$,calls,publish,type,submit};
}

test("today and related read only their own opaque anchors and never interpret HTML", async () => {
  const {$,calls} = review();
  await settle();
  assert.equal($("h1").textContent, initial.title);
  assert.equal($("#note").textContent, one.note);
  assert.equal($("#risk").textContent, one.risk);
  assert.match($("#panel").textContent,/file.el:7 my-option does X/);
  const rows = $("#panel").children[2].firstChild.firstChild.children;
  assert.equal(rows[1].className,"line hit");
  assert.equal(rows[1].textContent,"7"+source.lines[1]);
  await $("#related").onclick();
  assert.match($("#panel").textContent,/test.el:8 calls X/);
  assert.doesNotMatch($("#panel").textContent,/my-option/);
  await $("#panel").children[1].children[1].onclick();
  await $("#next").onclick();
  assert.match($("#panel").textContent,/new.el is new/);
  await $("#related").onclick();
  assert.match($("#panel").textContent,/No related code/);
  assert.deepEqual(calls,[
    ["plan.excerpt",{id:"r1"}],["plan.excerpt",{id:"r2"}],["plan.open",{id:"r2"}]
  ]);
});

test("proposals distinguish diffs, pseudocode and incomplete or absent samples", () => {
  const {$,calls} = review(undefined,{...initial,steps:[
    one,two,{...two,id:"S3",proposed:"~~~pseudo\nReview X"},{...two,id:"S4",proposed:"Text only."}
  ]});
  $("#proposed").onclick();
  const panel = $("#panel");
  assert.match(panel.textContent,/Add Y because Z.*Proposed diff.*-old\+new.*Keep X/);
  assert.deepEqual(panel.children[2].children.map(line => line.className),["del","ins"]);
  $("#next").onclick();
  $("#proposed").onclick();
  assert.match(panel.textContent,/Pseudocode.*\+example/);
  assert.equal(panel.children[1].firstChild.className,"");
  $("#next").onclick();
  $("#proposed").onclick();
  assert.match(panel.textContent,/Review X.*incomplete/);
  $("#next").onclick();
  $("#proposed").onclick();
  assert.equal(panel.textContent,"Text only.");
  assert.equal(calls.length,1);
});

test("a late excerpt cannot replace a different selection or enable stale navigation", async () => {
  let resolve;
  const refs = [...one.todayRefs,...one.relatedRefs];
  const {$} = review((_,args) => args.id === "r1" ? new Promise(done => { resolve = done; }) :
    {...source,stale:true},{...initial,steps:[{...one,todayRefs:refs}]});
  const [picker,open] = $("#panel").children[1].children;
  picker.selectedIndex = 1;
  await picker.onchange();
  resolve({...source,lines:["wrong source"]});
  await settle();
  assert.match($("#panel").textContent,/Source changed/);
  assert.doesNotMatch($("#panel").textContent,/wrong source/);
  assert.ok(open.disabled);
});

test("review progress follows Emacs across map, dependency and next unread jumps", async () => {
  const {$,calls,publish} = review();
  const fork = $("#map").children[1];
  assert.ok(fork.classList.contains("fork") && fork.classList.contains("linked"));
  await $("#mark").onclick();
  assert.deepEqual(calls[1],["plan.review",{id:"S1",reviewed:true}]);
  assert.match($("#progress").textContent,/0 reviewed/);
  publish({...initial,reviewed:["S1","S2"]});
  assert.equal($("#mark")["aria-pressed"],"true");
  await $("#unread").onclick();
  assert.match($("h2").textContent,/S3/);
  assert.ok($("#unread").disabled);
  await $("#after").children[1].onclick();
  assert.match($("h2").textContent,/S1/);
  await fork.firstChild.onclick();
  assert.match($("h2").textContent,/S2/);
  await $("#mark").onclick();
  assert.deepEqual(calls.at(-1),["plan.review",{id:"S2",reviewed:false}]);
});

test("map shows the source location and preserves multiple prerequisites", () => {
  const steps = [
    {...one, today:"`let` binds state in `file.el:7`.", check:"Expect **`nil`** for a **duplicate**."},
    two, {...two,id:"S3",after:["S1","S2"]}
  ];
  const {$} = review(undefined,{...initial,steps});
  const [first,second,third] = $("#map").children;
  assert.match(first.firstChild.textContent,/file\.el:7$/);
  assert.doesNotMatch(first.firstChild.textContent,/let/);
  assert.match(second.firstChild.textContent,/new\.el$/);
  assert.ok(third.classList.contains("linked"));
  assert.match(third.firstChild.textContent,/After S1, S2/);
  assert.equal($("#check").textContent,"Check · Expect nil for a duplicate.");
  assert.ok($("#check").children.some(node => node.tag === "code" && node.textContent === "nil"));
});

test("the keyboard tour uses one tab stop even for long plans", () => {
  const steps = Array.from({length:140},(_,i) => ({...two,id:"S"+(i+1),after:i ? ["S"+i] : []}));
  const {$} = review(undefined,{...initial,steps});
  const cards = $("#map").children.map(level => level.firstChild);
  cards[0].onkeydown({key:"End",preventDefault() {}});
  assert.match($("#progress").textContent,/Step 140 of 140/);
  assert.deepEqual(cards.filter(card => card.tabIndex === 0),[cards[139]]);
  cards[139].onkeydown({key:"ArrowLeft",preventDefault() {}});
  assert.match($("#progress").textContent,/Step 139 of 140/);
});

test("feedback stays with its step and survives concurrent updates, edits and failures", async () => {
  let done;
  const {$,submit,type,publish,calls} = review(name => name === "plan.feedback"
    ? new Promise(resolve => { done = resolve; }) : source);
  $("#comment").onclick();
  type("Check existing callers.");
  const pending = submit();
  await submit();
  publish({...initial,reviewed:["S2"]});
  assert.equal($("#draft").disabled,true);
  type("Another thought");
  await $("#next").onclick();
  assert.equal($("textarea").value,"");
  done({ok:true});
  await pending;
  await $("#back").onclick();
  assert.equal($("textarea").value,"Another thought");
  assert.deepEqual(calls.filter(([name]) => name !== "plan.excerpt"),
    [["plan.feedback",{id:"S1",message:"Check existing callers."}]]);
  const second = submit();
  done({error:"Plan changed"});
  await second;
  assert.match($("output").textContent,/Plan changed/);
  assert.equal($("textarea").value,"Another thought");
});

test("unstructured and oversized handoffs show the original text, including unmatched sections", async () => {
  const {$,calls} = review((_,args) => args.offset ? {text:"<details>"} : {text:"intro\n",next:6},
    {...initial,steps:[],warning:"Unclosed block."});
  await settle();
  assert.equal($("#warning").textContent,"Unclosed block.");
  assert.equal($("#original").textContent,"intro\n<details>");
  assert.deepEqual(calls,[["plan.original",{}],["plan.original",{offset:6}]]);
});

test("closing the full handoff stops further chunks and preserves the tour", async () => {
  let finish;
  const {$,calls} = review(name => name === "plan.original"
    ? new Promise(resolve => { finish = resolve; }) : Promise.reject(Error("Source unavailable")));
  await settle();
  assert.match($("#panel").textContent,/Source unavailable/);
  $("#proposed").onclick();
  const pending = $("#full").onclick();
  await $("#full").onclick();
  finish({text:"intro",next:5});
  await pending;
  assert.equal(calls.length,2);
  assert.ok($("#original").hidden);
  assert.match($("#panel").textContent,/Proposed diff/);
});
