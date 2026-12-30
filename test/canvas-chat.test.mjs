// Exercise the trusted chat controls and the sandbox's message port together.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";

const html = readFileSync(new URL("../canvas/host.html", import.meta.url), "utf8");
const source = html.slice(html.indexOf("<script>")+8, html.lastIndexOf("</script>"));
const owner = {target:"owner", label:"Attached chat"};
const other = {target:"opaque-token", label:"Second chat"};

async function open(chat, respond, chatAvailable=false) {
  const elements = {}, listeners = {}, calls = [], replies = [];
  for (const id of ["chat","composer","destination","attached","feedback","ask","question","send","draft"]) {
    assert.ok(html.includes('id="'+id+'"'));
    elements[id] = {value:"", hidden:true, focus(){}, setAttribute(){}};
  }
  const label = {}, frame = {contentWindow:{}};
  elements.destination.querySelector = () => label;
  const userActivation = {isActive:true};
  await runInNewContext(source, {
    document:{
      querySelector:selector=>selector==="iframe" ? frame : {},
      getElementById:id=>elements[id]
    },
    navigator:{userActivation}, addEventListener(type, fn) { listeners[type] = fn; },
    removeEventListener() {}, setTimeout() {}, crypto:{randomUUID:()=>"view"},
    location:{hash:"#canvas"}, history:{}, sessionStorage:{getItem:()=>"key"},
    fetch:async (_, options)=>{
      const request = JSON.parse(options.body);
      if (request.method==="load") return {ok:true,json:async ()=>({result:{
        version:1, revision:0, state:{}, title:"Agenda", html:"<p>Ready</p>", chat, chatAvailable
      }})};
      calls.push(request);
      const result = await respond(request);
      return {ok:true,json:async ()=>({result})};
    }
  });
  const port = {postMessage:message=>replies.push(structuredClone(message))};
  listeners.message({source:frame.contentWindow,origin:"null",data:"connect",ports:[port]});
  const window = {};
  runInNewContext(frame.srcdoc.split("<script>")[1].split("</script>")[0], {
    window, MessageChannel:class {port1={}}, addEventListener(){}, parent:{postMessage(){}}
  });
  const call = (name,args)=>port.onmessage({data:{type:"call",id:2,name,args,target:"forged"}});
  const click = (button,isTrusted=true)=>button.onclick({currentTarget:button,isTrusted});
  const type = text=>{ elements.question.value=text; elements.question.oninput(); };
  return {...elements,frame,label,calls,replies,call,click,type,userActivation,gptel:window.gptel};
}

test("a host without chat routing retains the existing app controls", async ()=>{
  const ui = await open(undefined, ()=>({submitted:true}), true);
  assert.ok(ui.chat.hidden);
  assert.equal(ui.gptel.chatAvailable,true);
  await ui.call("chat.send",{message:"Hello"});
  assert.equal(ui.calls[0].method,"call");
  assert.deepEqual(ui.replies[0],{id:2,result:{submitted:true}});
});

test("the chat picker routes app gestures without sharing destination details with the frame", async ()=>{
  const ui = await open(owner, ({method,name})=>{
    if (method==="chooseChat") return other;
    if (name==="chat.draft") return {drafted:true,...other};
    return {submitted:true,...owner};
  });
  assert.equal(ui.chat.hidden,false);
  assert.equal(ui.attached.hidden,true);
  assert.equal(ui.label.textContent,owner.label);
  assert.ok(!ui.frame.srcdoc.includes(owner.label));
  assert.deepEqual(ui.calls,[]);
  await ui.call("chat.send",{message:"Hello",target:"forged"});
  assert.equal(ui.calls[0].target,"owner");
  assert.deepEqual(ui.calls[0].args,{message:"Hello"});
  assert.deepEqual(ui.replies.shift(),{id:2,result:{submitted:true}});
  await ui.click(ui.destination);
  assert.equal(ui.label.textContent,other.label);
  assert.equal(ui.attached.hidden,false);
  const args = {ids:["item"],revision:5,image:"crop",message:"Question"};
  await ui.call("chat.draft",{...args,target:"owner"});
  assert.equal(ui.calls[2].method,"chat");
  assert.equal(ui.calls[2].target,other.target);
  assert.deepEqual(ui.calls[2].args,args);
  assert.deepEqual(ui.replies.shift(),{id:2,result:{drafted:true}});
  await ui.click(ui.attached);
  assert.equal(ui.label.textContent,owner.label);
  ui.userActivation.isActive=false;
  await ui.call("chat.send",{message:"No gesture"});
  assert.match(ui.replies.shift().error,/gesture/);
  assert.equal(ui.calls.length,3);
});

test("standalone chat asks once, preserves edits in flight and never falls back on error", async ()=>{
  let finish;
  const ui = await open({}, ({method,name})=>{
    if (method==="chooseChat") return other;
    if (name==="chat.send") return new Promise(resolve=>{ finish=resolve; });
    throw Error("Chat unavailable: " + other.label + " " + other.target);
  });
  assert.equal(ui.gptel.chatAvailable,true);
  assert.ok(ui.composer.hidden);
  await ui.click(ui.ask);
  assert.equal(ui.composer.hidden,false);
  ui.type("Original");
  await ui.click(ui.send,false);
  assert.deepEqual(ui.calls,[]);
  const pending = ui.click(ui.send);
  await new Promise(resolve=>setImmediate(resolve));
  assert.deepEqual(ui.calls.map(c=>c.method),["chooseChat","chat"]);
  assert.equal(ui.calls[1].target,other.target);
  assert.deepEqual(ui.calls[1].args,{message:"Original"});
  ui.type("Next");
  assert.ok(ui.send.disabled && ui.draft.disabled && ui.destination.disabled);
  await ui.call("chat.send",{message:"Concurrent"});
  assert.match(ui.replies.shift().error,/progress/);
  finish({submitted:true});
  await pending;
  assert.equal(ui.question.value,"Next");
  await ui.click(ui.draft);
  assert.equal(ui.question.value,"Next");
  assert.ok(!ui.draft.disabled);
  await ui.call("chat.draft",{message:"From app"});
  assert.match(ui.feedback.textContent,/Chat unavailable/);
  assert.ok(ui.replies[0].error);
  for (const secret of [other.label,other.target]) assert.ok(!ui.replies[0].error.includes(secret));
  assert.deepEqual(ui.calls.slice(2).map(c=>c.target),[other.target,other.target]);
});

test("cancelling the picker sends nothing and a later explicit draft clears its own message", async ()=>{
  let cancelled=true;
  const ui=await open({}, ({method})=>{
    if (method==="chooseChat") return cancelled ? null : other;
    return {drafted:true};
  });
  await ui.click(ui.ask);
  ui.type("Please review");
  await ui.click(ui.send);
  assert.equal(ui.question.value,"Please review");
  assert.deepEqual(ui.calls.map(c=>c.method),["chooseChat"]);
  cancelled=false;
  await ui.click(ui.draft);
  assert.deepEqual(ui.calls.map(c=>c.method),["chooseChat","chooseChat","chat"]);
  assert.equal(ui.calls[2].name,"chat.draft");
  assert.equal(ui.question.value,"");
});
