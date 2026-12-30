// Exercise the real frame installer and private host port without a display.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";

const html = readFileSync(new URL("../canvas/host.html",import.meta.url),"utf8");
const source = html.slice(html.indexOf("<script>")+8,html.indexOf("(async function host()"));
const name = "canvas.screenshot";

function frame(environment={}) {
  const messages=[], listeners={}, window={};
  let port;
  class MessageChannel {
    constructor() {
      port=this.port1={postMessage(data) { messages.push(structuredClone(data)); }};
    }
  }
  runInNewContext(source+"\ninstall({},7,false)", {
    MessageChannel, window, parent:{postMessage() {}}, structuredClone,
    addEventListener(type,fn) { listeners[type]=fn; }, ...environment
  });
  listeners.DOMContentLoaded();
  const capture=()=>port.onmessage({data:{type:"invoke",request:{id:5,name,args:{}}}});
  return {window, messages, capture, port};
}

test("a static document offers a host-only screenshot without consuming app actions", async ()=>{
  const {window:{gptel}, messages, capture}=frame();
  assert.deepEqual(messages.shift().actions.map(a=>a.name),[name]);
  assert.throws(()=>gptel.action(name,"Fake",()=>{}),/reserved/);
  await assert.rejects(gptel.call(name),/host/);
  for (let i=0;i<128;i++) gptel.action("app."+i,"App action",()=>{});
  await Promise.resolve();
  assert.equal(messages.shift().actions.length,128);
  await capture();
  assert.match(messages.shift().error,/visible view/);
  assert.deepEqual(messages,[]);
});

test("capture redacts drafts, preserves controls, bounds PNGs and reports the pictured revision", async ()=>{
  // Model only the copy, serialization and image boundaries. No mutations to
  // these source objects or host calls are necessary for the screenshot.
  const control = (tag,attrs={})=>({
    ...attrs, matches:selectors=>selectors.split(",").includes(tag),
    getClientRects:()=>[{}], scrollLeft:0,scrollTop:0
  });
  const root=control("html",{clientWidth:8192});
  const fields=[control("input",{value:"password"}),control("textarea",{value:"draft"}),
                control("option",{selected:true}),control("[data-private]",{value:"secret"})];
  for (const field of fields) field.parentElement=root;
  const copies = fields.map(({value})=>({
    value, replaceChildren(){delete this.value;}, removeAttribute(k){delete this[k];},
    setAttribute(k,v){this[k]=v;},toggleAttribute(k,v){this[k]=v;},
    style:{setProperty(k,v){this[k]=v;}}
  }));
  const clone={querySelectorAll:()=>copies,contains:()=>true};
  let finish;
  class Image { decode() { return new Promise(resolve=>{finish=resolve;}); } }
  class XMLSerializer { serializeToString() { return "<html/>"; } }
  const png="data:image/png;base64,";
  const sizes=[];
  const document={
    implementation:{createHTMLDocument:()=>({importNode:()=>clone})},
    documentElement:root, scrollingElement:root, querySelectorAll:()=>[root,...fields],
    createElement:()=>({
      getContext:()=>({fillRect(){},drawImage(){}}),
      toDataURL() {
        sizes.push([this.width,this.height]);
        return png+(sizes.length===1?"A".repeat(1500000):"AQID");
      }
    })
  };
  const {window, messages, capture, port}=frame({document,Image,XMLSerializer,getComputedStyle:()=>({})});
  Object.assign(window,{innerWidth:8192,innerHeight:2048,scrollX:0,scrollY:0});
  messages.shift();
  const pending=capture();
  await port.onmessage({data:{type:"state",state:{newer:true},revision:8}});
  finish();
  await pending;
  assert.equal(copies[0].value,undefined);
  assert.equal(copies[1].value,undefined);
  assert.equal(copies[2].selected,true);
  assert.equal(copies[3].style.visibility,"hidden");
  assert.equal(fields[1].value,"draft");
  assert.deepEqual(sizes[0],[4096,1024]);
  assert.ok(sizes[1][0]<4096);
  assert.deepEqual(messages,[{type:"result",id:5,result:{image:png+"AQID",
    width:sizes[1][0],height:sizes[1][1],revision:7,warnings:["Text fields hidden","Private content hidden"]}}]);
  assert.equal(window.gptel.state.revision,8);
});
