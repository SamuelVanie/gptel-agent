// Run the authoring examples with the installed browser API, no bundled app.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";
import {sandbox} from "./canvas-sandbox.mjs";

const guide = name => readFileSync(new URL("../skills/"+name+"/SKILL.md",import.meta.url),"utf8");
const snippet = (lang,skill="canvas") => guide(skill).split("```"+lang+"\n")[1].split("```")[0];
const script = snippet("html").split("<script>")[1].split("</script>")[0];

test("the use-canvas example operates the new canvas through its registered control",async ()=>{
  const {window,messages,send} = sandbox();
  const input = {}, output = {};
  const document = {querySelector:selector=>({input,output})[selector]};
  runInNewContext(script,{gptel:window.gptel,document});
  const tool = JSON.parse(snippet("json","use-canvas"));
  assert.equal(tool.action,"invoke");
  await Promise.resolve();
  const registration = messages.shift();
  assert.equal(registration.type,"register");
  assert.deepEqual(registration.actions.map(action=>action.name),[tool.name]);
  assert.equal(output.textContent,"50%");
  assert.deepEqual(messages,[]);

  // The host commits each shallow patch and acknowledges it to the iframe.
  async function commit(value, revision) {
    await new Promise(resolve=>setImmediate(resolve));
    const {type,id,patch,revision:base} = messages.shift();
    assert.equal(type,"patch");
    assert.equal(base,revision-1);
    assert.deepEqual(patch,{value});
    await send({id,result:{state:patch,revision}});
  }
  input.valueAsNumber=30;
  const fromUI=input.onchange();
  await commit(30,1);
  await fromUI;
  assert.equal(output.textContent,"30%");

  const invoke = args=>send({type:"invoke",request:{id:99,name:tool.name,args}});
  const fromAgent=invoke(JSON.parse(tool.data));
  await commit(65,2);
  await fromAgent;
  assert.deepEqual(messages.shift(),{type:"result",id:99,result:{value:65}});
  assert.equal(input.value,65);
  assert.equal(output.textContent,"65%");
  await invoke({value:105});
  assert.match(messages.shift().error,/integer/);
  assert.equal(window.gptel.state.revision,2);
  assert.deepEqual(messages,[]);
});

test("the optional ink example draws both handwriting and disconnected paths",()=>{
  const {window,messages} = sandbox();
  const render = runInNewContext(snippet("js")+"\nrenderInk",{gptel:window.gptel});
  const strokes=[];
  let line;
  const ctx = {
    save(){},restore(){},beginPath(){},moveTo(x,y){line=[[x,y]];},
    lineTo(x,y){line.push([x,y]);},stroke(){strokes.push(line);}
  };
  const rect=render(ctx,{kind:"writing",text:"Café",x:30,y:20,size:24});
  assert.deepEqual([...rect].slice(0,2),[30,20]);
  assert.ok(strokes.length>=4);
  strokes.length=0;
  const paths=[[[2,4],[12,8]],[[23,6],[24,4]]];
  render(ctx,{kind:"stroke",paths});
  assert.deepEqual(strokes,paths);
  assert.deepEqual(messages,[]);
});
