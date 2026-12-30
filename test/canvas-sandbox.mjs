// Exercise the same self-contained installer that the host sends to the iframe.
import {readFileSync} from "node:fs";
import {runInNewContext} from "node:vm";

const html = readFileSync(new URL("../canvas/host.html", import.meta.url), "utf8");
const source = html.slice(html.indexOf("<script>")+8, html.indexOf("(async function host()"));
const install = runInNewContext(source + "\ninstall.toString()");

export function sandbox({state={},revision=0,chat=false}={}) {
  const window = {}, messages = [];
  let port;
  class MessageChannel {
    constructor() {
      port = this.port1 = { postMessage(data) { messages.push(structuredClone(data)); } };
    }
  }
  runInNewContext(`(${install})(initial, revision, chat)`, {
    window, MessageChannel, structuredClone, addEventListener() {}, parent:{postMessage() {}},
    initial:structuredClone(state),revision,chat
  });
  const send = data => port.onmessage({data:structuredClone(data)});
  return {window, messages, send, ink:window.gptel.ink};
}
