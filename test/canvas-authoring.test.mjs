// Run the authoring examples with the installed browser API, no bundled app.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";
import {sandbox} from "./canvas-sandbox.mjs";

const guide = name => readFileSync(new URL("../skills/"+name+"/SKILL.md",import.meta.url),"utf8");
const snippets = (lang,skill="canvas") => guide(skill).split("```"+lang+"\n")
  .slice(1).map(block=>block.split("```")[0]);
const script = snippets("html")[0].split("<script>")[1].split("</script>")[0];

test("the use-canvas examples read a user's selection and edit the agenda by ID",async ()=>{
  const {window,messages,send} = sandbox();
  const select = {value:"demo"}, input = {}, output = {};
  const document = {querySelector:selector=>({select,input,output})[selector]};
  runInNewContext(script,{gptel:window.gptel,document});
  const [read,edit] = snippets("json","use-canvas").map(text=>JSON.parse(text));
  await Promise.resolve();
  const registration = messages.shift();
  assert.equal(registration.type,"register");
  const names = registration.actions.map(action=>action.name);
  async function invoke({action,name,data}) {
    assert.equal(action,"invoke");
    assert.ok(names.includes(name));
    await send({type:"invoke",request:{id:99,name,args:JSON.parse(data)}});
    const reply = messages.shift();
    assert.equal(reply.type,"result");
    assert.equal(reply.id,99);
    assert.deepEqual(messages,[]);
    return reply;
  }

  // The host commits each shallow patch and acknowledges it to the iframe.
  async function commit(expected, revision) {
    await new Promise(resolve=>setImmediate(resolve));
    const {type,id,patch,revision:base} = messages.shift();
    assert.equal(type,"patch");
    assert.equal(base,revision-1);
    assert.deepEqual(patch,expected);
    await send({id,result:{state:{...window.gptel.state.value,...patch},revision}});
  }

  // The host has no saved values yet, but the default agenda is already full.
  assert.deepEqual((await invoke(read)).result,{
    revision:0,selected:"demo",minutes:{demo:20,questions:10},remaining:0
  });
  assert.equal(output.textContent,"20 min · 0 min left");
  select.value="questions";
  select.onchange();
  assert.equal(input.value,10);
  input.valueAsNumber=12;
  const fromUI=input.onchange();
  await commit({questions:12},1);
  await fromUI;
  assert.equal(output.textContent,"12 min · 2 min over");
  assert.deepEqual((await invoke(read)).result,{
    revision:1,selected:"questions",minutes:{demo:20,questions:12},remaining:-2
  });

  // Local navigation changes neither the revision nor the target of an edit.
  const navigate = {action:"invoke",name:"app.selectPart",data:'{"id":"demo"}'};
  assert.equal((await invoke(navigate)).result.selected,"demo");
  assert.equal(select.value,"demo");
  const fromAgent=invoke(edit);
  await commit({questions:5},2);
  const current = {revision:2,selected:"demo",minutes:{demo:20,questions:5},remaining:5};
  assert.deepEqual((await fromAgent).result,{id:"questions",...current});
  assert.deepEqual((await invoke(read)).result,current);
  assert.equal(input.value,20);
  assert.equal(output.textContent,"20 min · 5 min left");
  select.value="questions";
  select.onchange();
  assert.equal(input.value,5);

  assert.match((await invoke(edit)).error,/changed/);
  assert.match((await invoke({...edit,data:'{"id":"other","minutes":3}'})).error,/Unknown/);
  assert.match((await invoke({...edit,data:'{"id":"demo","minutes":31}'})).error,/integer/);
  assert.equal(window.gptel.state.revision,2);
  assert.equal((await invoke(read)).result.remaining,5);

  // A failed user edit leaves the same committed values and error on both sides.
  input.valueAsNumber=8;
  const rejected=input.onchange();
  await new Promise(resolve=>setImmediate(resolve));
  const pending=messages.shift();
  assert.equal(pending.type,"patch");
  await send({id:pending.id,error:"Canvas changed"});
  await rejected;
  assert.equal(input.value,5);
  assert.match(output.textContent,/Canvas changed/);
  assert.deepEqual((await invoke(read)).result,{...current,selected:"questions",saveError:"Canvas changed"});
});

test("the optional ink example draws both handwriting and disconnected paths",()=>{
  const {window,messages} = sandbox();
  const render = runInNewContext(snippets("js")[0]+"\nrenderInk",{gptel:window.gptel});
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
