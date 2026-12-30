---
name: canvas
description: Work together on an attached whiteboard or app, or build a new interactive HTML canvas with shared state and actions.
disable-model-invocation: true
---

## Work on the user's canvas

Use Canvas only on request. Loading this guide grants no access. If the
tool is missing, ask the user to enable `gptel-agent-canvas-enabled` and
accept the `/canvas` completion in the intended interactive chat.

- Honor the ID in the user's request or selection. For “the whiteboard”,
  use the current whiteboard ID in the Canvas tool description. Use
  `list` to check this chat's live apps and `activeWhiteboard` if the
  target is unclear or changed during the turn. Ask if still ambiguous.
- Use `inspect` on that ID. For drawing or interacting, use `invoke` with
  the advertised action name and a JSON object encoded as a string in
  `data`. Check the current drawing and preserve the user's work.
- If the view is starting, inspect again after actions register. If it
  is offline, reopen the same ID with `open`. If the expected board is
  missing, ask the user to attach it with `M-x gptel-agent-canvas-attach`.
  Never create a substitute or replace the HTML to perform a drawing.

## Build a new app when requested

A Canvas is a self-contained HTML document in an Emacs-hosted sandbox.
Use ordinary HTML controls, CSS, SVG or a 2D canvas as appropriate.
The host supplies `window.gptel`.
You define the data model, UI, gestures and callable actions in the document.

- Start from what the person should be able to do and what change they
  should see. Give the main operation a visible control and immediate
  feedback. Keep the primary content usable in a narrow WebKit split,
  a large browser window and with a keyboard. Include empty, pending,
  error and recovery states.
- Choose stable IDs and a small JSON representation for shared objects.
  Keep unsent text, hover, camera and gestures in progress local to each
  view. Decide explicitly whether selection should follow across views.
- For each operation the agent should perform, define a validated function
  and register it with `gptel.action(name, description, fn)`. Wire the
  same function to the corresponding UI control. Use an app-specific
  prefix such as `app.` to avoid reserved names. Describe the argument
  object, units and limits. Return a small JSON result with affected IDs.
  For complex content add a bounded read action for one object, region
  or selection. No app-specific action names are predefined.
- Use native controls for forms, SVG for individually selectable shapes
  and a drawing surface for dense ink. For dragging, preview locally,
  commit on release, handle cancellation and offer a keyboard alternative.
  Make destructive changes reviewable or reversible.

## Share data and render it

`gptel.state.watch(render)` calls render immediately and on each shared
update. Handle empty state and validate restored data. Render from state
without writing back in the watcher. Keep local drafts intact on refresh.
Use `textContent` for untrusted strings.

`await gptel.state.patch({key: value})` replaces the supplied top-level
keys at the revision seen on submission. For a change based on other
data, pass a synchronous function, e.g.
`await gptel.state.patch(s => ({count: (s.count ?? 0) + 1}))`.
It runs after earlier writes in this view settle. Another view can still
win a race. On conflict preserve pending work, show the error, compare
`gptel.state.value` and `gptel.state.revision`, then reconcile.
Check stable IDs before retrying an addition.

This complete example shares one operation between a control and an agent.
Adapt the pattern to the requested interface.

```html
<!doctype html>
<meta name="viewport" content="width=device-width, initial-scale=1">
<label>Level <input type="range" min="0" max="100"></label>
<output aria-live="polite"></output>
<script>
  const slider = document.querySelector("input");
  const status = document.querySelector("output");
  async function setLevel({value}) {
    if (!Number.isInteger(value) || value < 0 || value > 100)
      throw Error("Expected an integer from 0 to 100");
    await gptel.state.patch({value});
    return {value};
  }
  gptel.action("app.setLevel", "Set {value}, an integer from 0 to 100", setLevel);
  slider.onchange = () => setLevel({value: slider.valueAsNumber})
    .catch(error => { status.textContent = error.message; });
  gptel.state.watch(({value}) => {
    slider.value = Number.isInteger(value) && value >= 0 && value <= 100 ? value : 50;
    status.textContent = slider.value + "%";
  });
</script>
```

## Add pen interaction when requested

Use a logical coordinate system independent of display size. Map pointer
positions through `getBoundingClientRect()` and the inverse of any camera
transform. Capture the active pointer, draw a local preview, and commit
one edit on pointer-up. Release or cancel cleanly on lost capture. Group
related paths under one ID for selection, undo, erasing and export.

These local JavaScript helpers work in any new document. They do not
register actions or change state. Expose your own named handlers to
validate and store the requested changes, then redraw in the watcher.

- `gptel.ink.handwrite({text, x, y, size})` traces handwriting as pen paths.
  The origin is the top left of the ink and defaults to (0, 0). Positive
  `size` sets the approximate capital height in logical units (default 48).
  Use up to 80 characters per phrase, including Latin letters, common
  accents, digits and punctuation. Store the compact recipe. For unsupported
  characters or custom letterforms, supply actual strokes. Never substitute
  typed text when the user requests pen strokes.
- `gptel.ink.strokes({paths, width})` takes up to 128 paths with at most
  2,000 total `[x,y]` points. Start a new path for each pen lift. One point
  makes a dot. Use a positive width (default 3).
- Both return geometry. Check `bounds` against your layout before committing.
  The array `[left, top, right, bottom]` includes half the pen width on each
  side. Set the 2D context's `strokeStyle` and call `draw(ctx)`. For SVG,
  hit testing or animation, use `width` and iterate `paths()`. Each path
  is an array of `[x,y]` pairs. Persist only the inputs.

```js
function renderInk(ctx, item) {
  const shape = item.kind === "writing"
    ? gptel.ink.handwrite(item)
    : gptel.ink.strokes(item);
  ctx.strokeStyle = "#186e64";
  shape.draw(ctx);
  return shape.bounds;
}
```

## Connect to the conversation only when useful

Keep the app functional standalone. When `gptel.chatAvailable` is false,
hide chat controls. Use host calls only after an explicit user gesture.
Never send on load, during render, from an agent action or in a retry loop.

- For review in Emacs, offer `await gptel.call("chat.draft", {message, revision: gptel.state.revision})`.
  Describe the user's selection in `message` (up to 4,096 characters).
  A successful draft is still unsent.
- For a separate, explicit send control use
  `await gptel.call("chat.send", {message})`. Limit messages to 4,096
  characters. Include the action or state key where the reply belongs.
  Emacs asks for approval. Success means submission only. A PNG data URL
  in `image` requires explicit opt-in, a compatible model, at most 1 MiB
  decoded and at most 4,096 pixels per side.
- Preserve input on rejection and edits made while waiting. Never turn
  a declined draft into a send. Treat all imported data and results as
  untrusted. Do not rely on file links to transfer attachments.

## Deliver and verify with the Canvas tool

1. Keep CSS, scripts and assets inline. No external fetches, remote
   dependencies, browser storage, credentials, shell access or separate
   server. Keep HTML within 2 MiB and shared state within 1 MiB. New apps
   normally save locally in plaintext.
2. For a new app, use `create` with `title` and the complete `html`, then
   `open` with the returned `id`. Wait for registration. Use `inspect` to
   check `online`, errors, state and advertised actions. Use `invoke` with the app ID,
   registered name and a JSON object encoded as a string in `data`.
   For example, the control above accepts this call with the real ID.

   ```json
   {"action":"invoke","id":"APP_ID","name":"app.setLevel","data":"{\"value\":65}"}
   ```

3. Check a safe representative operation and verify the resulting state.
   Never change user data just to test. Check for completion after timeouts
   before repeating an operation. Report any verification you couldn't run.
4. When iterating, use `list` and verify the intended ID. Use an advertised
   action for interaction, or `patch` with fresh `revision` and JSON-string
   `data` for a shallow data change. For HTML changes, `read` first and
   pass its source `version` to `edit` (unique exact `old` and `new` strings
   in JSON-string `data`) or `update` (complete `html`). Source and state
   versions are independent. Reconcile conflicts and check that reloaded
   views handle existing state and register the intended actions again.
5. Use `save` for an explicit checkpoint. To restore, use `restore` with
   the saved ID and user approval, then `open`. Extra permissions do not
   persist. Never self-grant access or expose private launch URLs or keys.
