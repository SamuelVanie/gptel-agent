// Exercise the shipped application with no browser, network or model.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";
import {sandbox} from "./canvas-sandbox.mjs";

const html = readFileSync(new URL("../canvas/whiteboard.html",import.meta.url),"utf8");
const source = html.split("<script>")[1].split("</script>")[0];
const {ink} = sandbox();
const settle = () => new Promise(resolve=>setImmediate(resolve));

function openBoard(initial={}, chatAvailable=true) {
  const elements = new Map(), actions = new Map(), listeners = {}, calls = [], images = [];
  let data = structuredClone(initial), revision = 0, id = 0, render, writes = 0;
  function createElement() {
    const context = {
      save(){},restore(){},strokes:[],clearRect(){this.strokes=[];this.labels=[];},
      beginPath(){this.path=[];},lineTo(...p){this.path.push(p);},moveTo(...p){this.path.push(p);},
      stroke(){this.strokes.push(this.path);},arc(){},fill(){},
      labels:[],fillRect(){},fillText(text){this.labels.push(text);},
      measureText(text){return {width:text.length*12};},
      ellipse(){},setLineDash(){},strokeRect(){},setTransform(...args){this.transform=args;}
    };
    return {
      style:{},hidden:true,value:"",append(){},focus(){},setPointerCapture(){},
      setAttribute(name,value){this[name] = value;},
      getBoundingClientRect(){return {left:0,top:0,width:1200,height:720};},
      getContext(){return context;},
      toDataURL(type) {
        assert.equal(type,"image/png");
        images.push({width:this.width,height:this.height,labels:context.labels});
        return "data:image/png;base64,TEST";
      }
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
    ink,state,chatAvailable,
    action(name,_doc,fn){actions.set(name,fn);},
    async call(name,args={}) {
      if (name.startsWith("chat.")) {
        calls.push({name,args:structuredClone(args)});
        return gptel.reply?.();
      }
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
  return {$,call:gptel.call,calls,gesture,publish,state,listeners,images,gptel,get writes(){return writes;}};
}

test("the whiteboard registers and undoes its own drawing actions",async ()=>{
  const board = openBoard();
  for (const [name,args,kind] of [
    ["board.handwrite",{x:80,y:60,text:"Bonjour !",size:64},"handwriting"],
    ["board.ink",{paths:[[[6,6],[5,12]],[[10,6],[9,12]],[[5,9],[10,9]]]},"ink"],
    ["board.arrow",{x:80,y:100,x2:180,y2:130,color:"blue"},"arrow"]
  ]) {
    const {id} = await board.call(name,args);
    const {revision} = board.state;
    const mark = await board.call("board.inspect",{id,revision});
    assert.equal(mark.kind,kind);
    assert.equal(mark.color,args.color ?? "lime");
    await board.call("board.undo",{id});
    assert.equal(await board.call("board.inspect",{id}),null);
  }
});

test("handwriting uses pen paths without text, even in a crop and after restore",async ()=>{
  const {call,$,state,images,calls} = openBoard();
  const text = "Bonjour, ça va ? Éléonore";
  const {id,bounds} = await call("board.handwrite",{x:45,y:60,text,size:50,color:"blue"});
  const ctx = $("canvas").getContext();
  assert.ok(ctx.strokes.length>20);
  assert.deepEqual(ctx.labels,[]);
  assert.deepEqual(bounds.slice(0,2),[45,60]);
  const strokes = structuredClone(ctx.strokes);
  for (const [x,y] of strokes.flat()) {
    assert.ok(x>=45 && x<=bounds[2] && y>=60 && y<=bounds[3]);
  }
  const {marks} = state.value;
  assert.equal(marks.length,1);
  assert.equal(marks[0].kind,"handwriting");
  assert.equal(marks[0].text,text);
  assert.ok(JSON.stringify(marks).length<250);
  assert.deepEqual(openBoard({marks}).$("canvas").getContext().strokes,strokes);
  assert.deepEqual((await call("board.inspect",{id})).bounds,bounds);
  await call("board.label",{x:50,y:60,text:"typed"});
  assert.deepEqual(ctx.labels,["typed"]);
  await call("board.select",{ids:[id]});
  $("#crop").checked=true;
  await $("#draft").onclick();
  assert.deepEqual(calls[0].args.ids,[id]);
  assert.equal(images[0].width,Math.ceil(bounds[2]+12)-33);
  assert.deepEqual(images[0].labels,[]);
  await call("board.erase",{id});
  assert.equal(ctx.strokes.length,0);
  await call("board.undo",{id});
  assert.deepEqual(ctx.strokes,strokes);
});

test("lettering covers the printable ASCII range, common accents and explicit line breaks",async ()=>{
  const {call,$} = openBoard();
  const ascii = Array.from({length:94},(_,i)=>String.fromCharCode(i+33)).join("");
  for (const text of [ascii.slice(0,47),ascii.slice(47),"Cœur, cafe\u0301\nnaïve… À demain !"]) {
    const {id,bounds} = await call("board.handwrite",{x:0,y:0,text,size:24});
    assert.ok(bounds.every(Number.isFinite));
    if (text.includes("\n")) assert.ok(bounds[3]>45);
    assert.ok($("canvas").getContext().strokes.length>=text.length/2);
    await call("board.undo",{id});
  }
});

test("multi-stroke ink leaves gaps, keeps dots and undoes the entire mark at once",async ()=>{
  const board = openBoard();
  const {call,$,state} = board;
  const paths = [[[30,10],[30,100]],[[90,10],[90,100]],[[60,120]]];
  const {id} = await call("board.ink",{paths,color:"orange"});
  assert.equal(board.writes,1);
  assert.equal(state.value.marks.length,1);
  assert.deepEqual($("canvas").getContext().strokes,paths.slice(0,2));
  assert.deepEqual((await call("board.inspect",{id})).paths,paths);
  const read = (x,y)=>call("board.inspect",{region:{x,y,x2:x+1,y2:y+1}});
  const summary = (await read(30,55)).marks[0];
  assert.equal(summary.strokeCount,3);
  assert.equal(summary.pointCount,5);
  assert.equal(summary.paths,undefined);
  assert.equal((await read(60,55)).total,0);
  assert.equal((await read(60,120)).total,1);
  await call("board.undo",{id});
  assert.deepEqual(state.value.marks,[]);
  await call("board.redo",{id});
  assert.deepEqual(state.value.marks[0].paths,paths);
});

test("malformed pen paths and unsupported or overflowing writing never produce partial marks",async ()=>{
  const board = openBoard();
  for (const paths of [null,[],[[]],[[0,0]],[[[5,3]],[[1201,4]]],[[[NaN,4]]],
                       Array(129).fill([[0,1]]),[Array(2000).fill([0,1]),[[0,2]]]]) {
    await assert.rejects(board.call("board.ink",{paths}),/paths/);
  }
  for (const args of [{x:-1},{text:"  "},{size:15},{size:161},{size:NaN},{x:1199},
                      {y:709},{text:"a".repeat(81)},{text:"Hello 🧩"},{color:"red"}]) {
    await assert.rejects(board.call("board.handwrite",{x:40,y:20,text:"Hello",...args}));
  }
  assert.equal(board.writes,0);
  assert.equal(board.$("#recovery").hidden,true);
  const {call} = openBoard({marks:[{id:"bad",kind:"ink",paths:[[]]},
    {id:"other",kind:"handwriting",text:"X",x:4,y:3,size:-4}]});
  assert.equal((await call("board.inspect")).skipped,2);
});

test("lost handwriting replies recover once and Ask agent recommends the pen actions",async ()=>{
  const {$,call,state,calls} = openBoard();
  state.rejectNext="lost reply";
  await assert.rejects(call("board.handwrite",{x:40,y:40,text:"Hi"}),/Resolve/);
  await $("#retry").onclick();
  assert.equal(state.value.marks.length,1);
  await call("board.undo",{id:state.value.marks[0].id});
  assert.deepEqual(state.value.marks,[]);
  $("form input").value="Handwrite hello";
  await $("form").onsubmit({preventDefault(){}});
  assert.match(calls[0].args.message,/board\.handwrite.*board\.ink.*\nHandwrite hello$/);
});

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

test("every shape has shared geometry, validation and a named operation",async ()=>{
  const {call,$,gesture} = openBoard();
  const corners = {x:100,y:100,x2:400,y2:300};
  for (const kind of ["rect","line","ellipse","arrow"]) {
    const {id} = await call("board.shape",{kind,...corners});
    assert.deepEqual(await call("board.inspect",{id}),{id,kind,...corners,color:"lime",author:"agent"});
    $("#"+kind).onclick();
    await gesture([[100,100],[400,300]]);
  }
  const {id} = await call("board.arrow",{x:10,y:15,x2:40,y2:15,color:"orange"});
  assert.equal((await call("board.inspect",{id})).kind,"arrow");
  const {marks,total} = await call("board.inspect");
  assert.equal(total,9);
  assert.deepEqual(marks.filter(m=>m.author==="user").map(m=>m.kind),["rect","line","ellipse","arrow"]);
  await assert.rejects(call("board.shape",{...corners,kind:"unknown"}),/rect/);
  await assert.rejects(call("board.shape",{...corners,kind:"ellipse",x2:100}),/nonempty/);
  await assert.rejects(call("board.arrow",{...corners,x:-1}),/within the board/);
  await assert.rejects(call("board.arrow",{...corners,color:"red"}),/chalk/);
  await assert.rejects(call("board.stroke",{points:[[1201,720]]}),/Invalid/);
  await assert.rejects(call("board.label",{x:20,y:10,text:" "}),/label/);
  assert.equal((await call("board.inspect")).total,9);
});

test("inspections page through a stable revision with bounded data and exact single lookup",async ()=>{
  const points = Array.from({length:2000},(_,i)=>[i%1201,i%721]);
  const marks = Array.from({length:27},(_,i)=>({id:String(i),kind:"stroke",points,secret:"unexpected"}));
  const {call,publish} = openBoard({marks,answer:"!".repeat(2000)});
  const first = await call("board.inspect");
  assert.equal(first.total,27);
  assert.equal(first.marks.length,20);
  assert.equal(first.next,20);
  assert.equal(first.answer.length,600);
  assert.ok(first.marks.every(m=>m.points.length===24 && m.pointCount===2000 && !("secret" in m)));
  assert.deepEqual(first.marks[0].points.at(-1),points.at(-1));
  assert.deepEqual((await call("board.inspect",{id:"0"})).points,points);
  const args = {offset:first.next,revision:first.revision};
  const page = await call("board.inspect",args);
  assert.equal(page.marks.length,7);
  assert.equal(page.next,undefined);
  assert.equal(page.answer,undefined);
  await assert.rejects(call("board.inspect",{limit:21}),/limit/);
  await assert.rejects(call("board.inspect",{offset:-1}),/offset/);
  publish({answer:"Updated"});
  await assert.rejects(call("board.inspect",args),/Board changed/);
});

test("old labels and strokes work without author metadata and unknown rows survive edits",async ()=>{
  const marks = [{id:"a",kind:"stroke",points:[[5,10],[25,20]]},
    {id:"b",kind:"label",x:25,y:10,text:"Hello",color:"orange"},
    null,7,{kind:"stroke",id:"bad",points:[["5",10]]},{id:"x",kind:"future"},
    {id:"dup",kind:"stroke",points:[[10,10]]},{id:"dup",kind:"stroke",points:[[20,10]]}];
  const {call,state} = openBoard({marks});
  const result = await call("board.inspect");
  assert.equal(result.total,2);
  assert.equal(result.skipped,6);
  assert.equal(await call("board.inspect",{id:"dup"}),null);
  await call("board.label",{x:200,y:40,text:"New"});
  assert.deepEqual(state.value.marks.slice(0,-1),marks);
});

test("selection by click, Shift, drag, ID and region respects actual paths and stays local",async ()=>{
  const marks = [
    {id:"diag",kind:"stroke",points:[[20,20],[240,240]]},
    {id:"a",kind:"label",x:175,y:30,text:"A"},
    {id:"b",kind:"ellipse",x:310,y:50,x2:390,y2:150}];
  const board = openBoard({marks,answer:"Unrelated"});
  const {$,gesture,call,publish} = board;
  const ids = async ()=> (await call("board.inspect",{selected:true})).marks.map(m=>m.id);
  $("#select").onclick();
  await gesture([[181,40]]);
  assert.deepEqual(await ids(),["a"]);
  await gesture([[350,50]],{shiftKey:true});
  assert.deepEqual(await ids(),["a","b"]);
  await gesture([[181,40]],{shiftKey:true});
  assert.deepEqual(await ids(),["b"]);
  await gesture([[170,10],[400,80]]);
  assert.deepEqual(await ids(),["a","b"]);
  await call("board.select",{ids:["diag"]});
  await assert.rejects(call("board.select",{ids:["missing"]}),/Unknown/);
  assert.deepEqual(await ids(),["diag"]);
  const region = {x:400,y:65,x2:150,y2:15};
  assert.deepEqual((await call("board.inspect",{region})).marks.map(m=>m.id),["a","b"]);
  const result = await call("board.select",{region});
  assert.equal(result.selected,true);
  assert.equal(result.revision,0);
  assert.equal(result.total,2);
  assert.equal(result.answer,undefined);
  assert.deepEqual(await ids(),["a","b"]);
  assert.equal(board.writes,0);
  publish({marks:marks.slice(0,2)});
  assert.deepEqual(await ids(),["a"]);
  await call("board.select",{ids:[]});
  assert.deepEqual(await ids(),[]);
});

test("erase and whole-gesture undo restore original layer order",async ()=>{
  const marks = [10,100,200,300].map(x=>({kind:"stroke",id:String(x),points:[[x,10]]}));
  const {$,gesture,call,state} = openBoard({marks});
  $("#erase").onclick();
  await gesture([[200,10],[10,10]]);
  assert.deepEqual(state.value.marks.map(m=>m.id),["100","300"]);
  await $("#undo").onclick();
  assert.deepEqual(state.value.marks,marks);
  await $("#redo").onclick();
  await call("board.erase",{id:"300"});
  await assert.rejects(call("board.erase",{id:"300"}),/No matching/);
  assert.deepEqual(state.value.marks.map(m=>m.id),["100"]);
  await call("board.undo",{id:"300"});
  await $("#undo").onclick();
  assert.deepEqual(state.value.marks,marks);
});

test("pan, zoom, fit and wheel keep world coordinates stable without shared writes",async ()=>{
  const board = openBoard();
  const {$,gesture,call,state} = board;
  assert.deepEqual(await call("board.zoom",{scale:2}),{x:300,y:180,scale:2});
  assert.deepEqual(await call("board.pan",{dx:10,dy:20}),{x:310,y:200,scale:2});
  $("#pan").onclick();
  await gesture([[600,360],[620,400]]);
  assert.deepEqual($("canvas").getContext().transform,[2,0,0,2,-600,-360]);
  assert.equal(board.writes,0);
  $("#pen").onclick();
  await gesture([[600,360],[640,400]]);
  assert.deepEqual(state.value.marks[0].points,[[600,360],[620,380]]);
  await call("board.select",{ids:["mark-1"]});
  assert.equal((await call("board.fit",{selected:true})).scale,8);
  $("#reset").onclick();
  $("canvas").onwheel({clientX:150,clientY:100,deltaY:-100,preventDefault(){}});
  await gesture([[150,100]]);
  assert.deepEqual(state.value.marks.at(-1).points,[[150,100]]);
  assert.equal(board.writes,2);
  assert.deepEqual(Object.keys(state.value),["marks"]);
  await assert.rejects(call("board.zoom",{scale:0}),/scale/);
  await assert.rejects(call("board.pan",{dx:Infinity,dy:0}),/finite/);
});

test("keyboard commands leave text fields alone and allow selection, delete, undo and redo",async ()=>{
  const {listeners,gesture,$,state,call} = openBoard();
  const key = async (key,options={})=>{
    listeners.keydown({key,target:$("canvas"),preventDefault(){},...options});
    await settle();
  };
  await key("a",{target:{tagName:"INPUT"}});
  await gesture([[100,100],[150,100]]);
  await key("a");
  await gesture([[200,100],[250,100]]);
  assert.deepEqual(state.value.marks.map(m=>m.kind),["stroke","arrow"]);
  await key("[");
  assert.equal((await call("board.inspect",{selected:true})).marks[0].kind,"arrow");
  await key("Delete");
  assert.equal(state.value.marks.length,1);
  await key("z",{metaKey:true});
  assert.equal(state.value.marks.length,2);
  await key("Z",{metaKey:true,shiftKey:true});
  assert.equal(state.value.marks.length,1);
  await key("]");
  await key("Escape");
  assert.equal((await call("board.inspect",{selected:true})).total,0);
});

test("Add to draft sends only IDs and revision unless the user opts in to a selection-only PNG",async ()=>{
  const {$,call,calls,images} = openBoard();
  await call("board.label",{x:100,y:100,text:"Public"});
  await call("board.label",{x:100,y:100,text:"Private"});
  await call("board.select",{ids:["mark-1"]});
  $("form input").value = "A separate question";
  $("#image").checked = true;
  await $("#draft").onclick();
  assert.deepEqual(calls,[{name:"chat.draft",args:{message:"",ids:["mark-1"],revision:2}}]);
  assert.equal(images.length,0);
  $("#crop").checked = true;
  await call("board.zoom",{scale:5,x:900,y:500});
  await $("#draft").onclick();
  assert.deepEqual(calls[1],{name:"chat.draft",args:{...calls[0].args,image:"data:image/png;base64,TEST"}});
  assert.deepEqual(images,[{width:96,height:61,labels:["Public"]}]);
  assert.equal($("#crop").checked,false);
  assert.equal($("form input").value,"A separate question");
  assert.equal($("#image").checked,true);
  await $("form").onsubmit({preventDefault(){}});
  assert.equal(calls[2].name,"chat.send");
  assert.deepEqual(images[1],{width:1200,height:720,labels:["Public","Private"]});
});

test("cancelled draft leaves selection available and a pending draft never picks up a later selection",async ()=>{
  const {$,gptel,call,calls} = openBoard();
  await call("board.label",{x:50,y:50,text:"First"});
  await call("board.label",{x:75,y:90,text:"Second"});
  await call("board.select",{ids:["mark-1"]});
  gptel.reply = ()=>Promise.reject(Error("Draft declined"));
  await $("#draft").onclick();
  assert.match($("output").textContent,/Draft declined/);
  assert.equal($("#draft").disabled,false);
  let resolve;
  gptel.reply = ()=>new Promise(fn=>{resolve=fn;});
  const pending = $("#draft").onclick();
  await call("board.select",{ids:["mark-2"]});
  await $("#draft").onclick();
  assert.equal(calls.length,2);
  assert.deepEqual(calls[1].args.ids,["mark-1"]);
  resolve({drafted:true});
  await pending;
  assert.equal((await call("board.inspect",{selected:true})).marks[0].id,"mark-2");
  assert.equal($("#draft").disabled,false);
});

test("oversized selections stay inspectable without silently drafting the first page",async ()=>{
  const marks = Array.from({length:21},(_,i)=>({id:String(i),kind:"stroke",points:[[i,1]]}));
  const {$,call,calls} = openBoard({marks});
  const result = await call("board.select",{ids:marks.map(m=>m.id)});
  assert.equal(result.total,21);
  assert.equal(result.marks.length,20);
  assert.equal($("#draft").disabled,true);
  await $("#draft").onclick();
  assert.deepEqual(calls,[]);
});

test("a question during a pending edit stays unsent until another gesture",async ()=>{
  const {$,call,calls,state,images} = openBoard();
  let release;
  const save = state.patch;
  state.patch = patch=>new Promise(resolve=>{ release=()=>resolve(save.call(state,patch)); });
  const edit = call("board.label",{x:100,y:100,text:"North"});
  await settle();
  $("form input").value = "Review this";
  $("#image").checked = true;
  const ask = ()=>$("form").onsubmit({preventDefault(){}});
  await ask();
  release();
  await edit;
  assert.deepEqual(calls,[]);
  assert.equal($("form input").value,"Review this");
  assert.equal($("#image").checked,true);
  await ask();
  assert.equal(calls.length,1);
  assert.deepEqual(images[0].labels,["North"]);
});

test("boards with chat disabled allow selection but never call chat actions",async ()=>{
  const {$,call,calls} = openBoard({},false);
  await call("board.label",{x:50,y:10,text:"Offline"});
  await call("board.select",{ids:["mark-1"]});
  assert.equal($("#selection").hidden,false);
  assert.equal($("#draft").hidden,true);
  assert.equal($("form").hidden,true);
  await $("#draft").onclick();
  await $("form").onsubmit({preventDefault(){}});
  assert.deepEqual(calls,[]);
});
