---
name: canvas
description: Create a new interactive HTML canvas from scratch for this discussion or for reuse across sessions.
disable-model-invocation: true
---

## Design a new canvas

Use this guide when the user asks for a new app. Loading it grants no
access. If the Canvas tool is missing, ask the user to send `/canvas`
at the start of a new message in the intended chat with tools enabled.

A Canvas is a self-contained HTML document in an Emacs-hosted sandbox.
Use ordinary HTML controls, CSS, SVG or a 2D canvas as appropriate.
The host supplies `window.gptel`.
You define the data model, UI, gestures and callable actions in the document.

## Give each app its own design

Follow any visual direction the user gives. Otherwise design a polished,
modern interface and choose the theme, palette and typography yourself,
without asking. Draw colors and shapes from the subject. Let the audience
and frequency of use guide the layout and density. Vary these choices
across unrelated apps and keep them stable across reloads and edits.

- Plan a compact palette before coding. Four to six named base colors
  usually suffice. Avoid falling back on a single hue for everything,
  blue-to-purple gradients, dark navy and slate, sandy beige, or espresso
  brown with orange. Watch for familiar pairings too, especially cream
  with terracotta and near-black with neon green or bright red. Use any
  of these when the user asks for it or the subject gives it a purpose.
- Open directly on the work. Give the most space to what the person
  manipulates or compares. Put the main action within reach of its result.
  Skip introductory banners and grids of summary cards unless they help
  with the task.
- Make one useful detail distinctive. A rehearsal timer might turn the
  remaining time into a dial you can drag. A transcript editor might align
  speaker changes and timestamps along a shared margin. Find the equivalent
  for this app.
- Build a small design system in inline CSS. Use custom properties for
  recurring colors by role (surface, text, action, selection), type sizes
  and spacing. Choose locally available fonts with fallbacks. Use weight,
  alignment and white space to guide the eye before adding borders or
  shadows. Keep related controls and inline SVG icons consistent.
- Give controls clear labels, visible keyboard focus and immediate feedback.
  Keep text legible against its background and pair status colors with text
  or symbols. Use motion to explain changes and respect reduced motion.
  Show the next action when empty, progress while waiting and a way to
  recover from errors.

Before delivery, review the actual CSS colors together. Would you choose
the same background and accents for an unrelated app? If so, revisit the
palette using a detail specific to this one. Check contrast again for
text, controls and selected items.

Review the layout for a narrow WebKit split and a wide browser. Let tools
wrap or collapse before shrinking content. Check icon alignment, long
labels, overflow and keyboard access. If you have no visual preview, review
the HTML and CSS and say what remains unverified. If swapping the title
would make the design fit any app, revisit the layout around the main task.

## Define the interactions

- Choose stable IDs and a small JSON representation for shared objects.
  Keep unsent text, hover, camera and gestures in progress local to each
  view. Decide explicitly whether selection should follow across views.
- For each operation the agent should perform, define a validated function
  and register it with `gptel.action(name, description, fn)`. Wire the
  same function to the corresponding UI control. Use an app-specific
  prefix such as `app.` to avoid reserved names. Describe the argument
  object, units and limits. Return a small JSON result with affected IDs.
  For complex content add a bounded read action for one object, region
  or selection. Register handlers during startup so the agent can discover
  them as soon as the view opens. No app-specific action names are predefined.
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

This intentionally unstyled example shows how a control and an agent
share one operation. Design the actual interface for the requested task.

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

## Choose the lifetime and deliver the app

1. Keep CSS, scripts and assets inline. No external fetches, remote
   dependencies, browser storage, credentials, shell access or separate
   server. Keep HTML within 2 MiB and shared state within 1 MiB.
2. Call Canvas `create` once with `title` and the complete `html`. Set
   `lifetime` to `"one-shot"` for this discussion only or `"persistent"`
   to save source and shared state across sessions. Omit it when the
   user has no preference. The result reports the effective lifetime.
   Persistent apps save locally in plaintext. A one-shot app skips the
   Canvas library, but ordinary chat history may still include the source.
3. Use `open` with the returned `id` to launch the new app. Check
   `actionNames` against your controls. If registration is still pending,
   query `actions` on the same ID for names, descriptions and errors.
   Verify that the user and agent can perform the same operation and
   see the same result.
4. Never change user data just to test. If a handler fails, fix the
   same app. Use `read` for the source `version`, then `edit` with unique
   `old` and replacement `new` strings in JSON-string `data`, or `update`
   with complete `html`. Pass the version you read. Verify registration
   after reload. Report unverified behavior and the app's lifetime.
   Never self-grant access or expose private launch URLs or keys.
