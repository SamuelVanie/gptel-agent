// Exercise the real sandbox bridge without launching a browser.
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {test} from "node:test";
import {runInNewContext} from "node:vm";
import {MessageChannel} from "node:worker_threads";

const source = readFileSync(new URL("../canvas/host.html", import.meta.url), "utf8")
  .split("<script>")[1].split("</script>")[0];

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
