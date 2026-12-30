// Exercise the shipped application with no browser, network or model.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";

const html = readFileSync(new URL("../canvas/whiteboard.html",import.meta.url),"utf8");
const source = html.split("<script>")[1].split("</script>")[0];
const settle = () => new Promise(resolve=>setImmediate(resolve));

function openBoard(initial={}, chatAvailable=true) {
  const elements = new Map(), actions = new Map(), listeners = {}, calls = [];
  let data = structuredClone(initial), revision = 0, id = 0, render, writes = 0;
  function createElement() {
    const context = {
      clearRect(){},beginPath(){},lineTo(){},moveTo(){},stroke(){},arc(){},fill(){},
      fillText(){},measureText(text){return {width:text.length*12};}
    };
    return {
      style:{},hidden:true,value:"",append(){},focus(){},setPointerCapture(){},
      setAttribute(name,value){this[name] = value;},
      getBoundingClientRect(){return {left:0,top:0,width:1200,height:720};},
      getContext(){return context;}
    };
  }
  function $(selector) {
    if (!elements.has(selector)) elements.set(selector,createElement());
    return elements.get(selector);
  }
  const document = {createElement,querySelector:$,addEventListener(key,fn){listeners[key]=fn;}};
  function publish(patch) {
    data = structuredClone({...data,...patch});
    revision++;
    render(structuredClone(data));
  }
  const state = {
    get value(){return structuredClone(data);},
    get revision(){return revision;},
    watch(fn){render=fn;fn(this.value);},
    async patch(patch) {
      writes++;
      if (this.rejectNext) {
        const error = this.rejectNext;
        this.rejectNext = null;
        if (error==="lost reply") publish(patch);
        throw Error(error);
      }
      publish(patch);
    }
  };
  const gptel = {
    state,chatAvailable,
    action(name,_doc,fn){actions.set(name,fn);},
    async call(name,args={}) {
      if (name.startsWith("chat.")) {calls.push({name,args:structuredClone(args)});return;}
      return structuredClone(await actions.get(name)(args));
    }
  };
  runInNewContext(source,{document,gptel,crypto:{randomUUID(){return "mark-"+(++id);}}});
  function gesture(points,options={}) {
    const emit = (type,[x,y])=>$("canvas")["onpointer"+type]({
      clientX:x,clientY:y,pointerId:1,button:0,...options
    });
    emit("down",points[0]);
    points.slice(1,-1).forEach(p=>emit("move",p));
    emit("up",points.at(-1));
    return settle();
  }
  return {$,call:gptel.call,calls,gesture,publish,state,listeners,get writes(){return writes;}};
}

test("a rejected stroke stays visible across renders and retries with the original ID",async ()=>{
  const board = openBoard();
  const {$,gesture,state,publish} = board;
  state.rejectNext = "Canvas changed";
  await gesture([[10,10],[80,40]]);
  assert.equal(state.value.marks,undefined);
  await board.call("board.label",{x:5,y:50,text:"Remote"});
  publish({answer:"Other work"});
  assert.equal($("#recovery").hidden,false);
  assert.match($("#recovery span").textContent,/mark-1.*Canvas changed/);
  assert.equal(board.writes,2);
  await Promise.all([$("#retry").onclick(),$("#retry").onclick()]);
  assert.equal(board.writes,3);
  assert.equal($("#recovery").hidden,true);
  assert.deepEqual(state.value.marks.map(m=>m.id),["mark-2","mark-1"]);
  assert.deepEqual(state.value.marks[1].points,[[10,10],[80,40]]);
  assert.equal(state.value.answer,"Other work");
});

test("Retry reconciles lost acknowledgements without a second write or duplicate",async ()=>{
  const board = openBoard();
  board.state.rejectNext = "lost reply";
  await board.gesture([[40,40]]);
  await board.$("#retry").onclick();
  assert.equal(board.writes,1);
  assert.equal(board.state.value.marks.length,1);
  assert.equal(board.$("#recovery").hidden,true);
  await board.$("#undo").onclick();
  assert.deepEqual(board.state.value.marks,[]);
});

test("failed additions queue separately and an ID collision never replaces an existing mark",async ()=>{
  const {$,state,gesture,publish} = openBoard();
  for (const x of [10,20]) {
    state.rejectNext = "Offline";
    await gesture([[x,10]]);
  }
  const other = {id:"mark-1",kind:"label",x:10,y:15,text:"Keep me",color:"blue"};
  publish({marks:[other]});
  await $("#retry").onclick();
  assert.match($("#recovery span").textContent,/already in use/);
  $("#discard").onclick();
  await $("#retry").onclick();
  assert.deepEqual(state.value.marks[0],other);
  assert.equal(state.value.marks[1].id,"mark-2");
  assert.equal($("#recovery").hidden,true);
});

test("named and local gestures have independent history, including checked undo and redo",async ()=>{
  const legacy = {id:"old",kind:"label",x:1,y:2,text:"Original",color:"lime"};
  const {$,state,gesture,call} = openBoard({marks:[legacy]});
  await assert.rejects(call("board.undo"),/No matching/);
  await gesture([[50,50]]);
  const {id} = await call("board.stroke",{points:[[40,40]]});
  await $("#undo").onclick();
  assert.deepEqual(state.value.marks.map(m=>m.id),["old",id]);
  await assert.rejects(call("board.undo",{id:"mark-1"}),/No matching/);
  await $("#redo").onclick();
  await call("board.undo",{id});
  assert.deepEqual(state.value.marks.map(m=>m.id),["old","mark-1"]);
  await call("board.redo",{id});
  assert.deepEqual(state.value.marks.map(m=>m.id),["old","mark-1",id]);
  await $("#undo").onclick();
  await gesture([[50,100]]);
  assert.equal($("#redo").disabled,true);
});

test("a failed undo can be tried again and a remote edit is never silently removed",async ()=>{
  const {call,state,publish} = openBoard();
  await call("board.label",{text:"Hello",x:1,y:2});
  state.rejectNext = "Canvas changed";
  await assert.rejects(call("board.undo"),/Canvas changed/);
  await call("board.undo");
  await call("board.redo");
  publish({marks:[{...state.value.marks[0],text:"Edited elsewhere"}]});
  await assert.rejects(call("board.undo"),/changed or was removed/);
  assert.equal(state.value.marks[0].text,"Edited elsewhere");
});
