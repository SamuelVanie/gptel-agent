---
name: canvas
description: Build a new interactive HTML canvas that the user and agent can inspect and operate together, in this discussion or across sessions.
disable-model-invocation: true
---

## Design a new canvas

Use this guide when the user asks for a new app. Loading it grants no
access. If the Canvas tool is missing, ask the user to send `/canvas`
at the start of a new message in the intended chat with tools enabled.

A Canvas is a self-contained HTML document in an Emacs-hosted sandbox.
The host supplies `window.gptel`. Build a polished app the user can operate
alone and hand over to the agent at any point. The user may choose a new
chat for a single question. An agent with no prior history must be able to
explain what the user sees, do the same meaningful work and verify the
outcome using only the app's state and advertised browser actions.

## Plan both sides of each interaction

Before laying out the app, walk through the user's task from first input
to finished work, including corrections. At each step imagine the user
stopping to ask “What am I looking at?”, “Why did this change?” or “Can
you do that for these too?” Map each step to the facts needed to answer,
the user control or gesture, a named agent action and an observable result.
Cover every major operation even when the user only describes the UI.

For example, on a ticket board, “Move the selected blockers to Review”
requires reading the current selection, identifying blockers and the
destination by ID, moving just those cards and checking their new column.
If the user can also change the filter, reorder cards by dragging or undo
the move, expose those operations too. Prefer a few composable actions
with explicit targets so the agent can handle new combinations of requests.

## Make the work inspectable

- Keep committed work in compact shared JSON with stable IDs, labels and
  relationships. Canvas `inspect` returns shared state and its revision.
  It cannot see the DOM, pixels or view-local variables. Keep enough
  structure to explain a chart point, calculation or drawing by its inputs.
- Register a read-only action such as `app.context` for the live view.
  Use the same data and calculations as rendering. Return the revision
  and relevant context such as active screen, selected IDs, filters, sort,
  visible range, effective defaults, totals, progress and errors. Explain
  blocked actions and include the last change when it helps explain a
  result. Reads must leave the selection, view and data untouched.
- Make all task content reachable, including items outside the current
  view. For large collections, return bounded summaries with IDs, counts
  and a way to fetch the next page and exact details by ID or region.
  Distinguish visible, selected and all items. Flag incomplete results
  and changes of revision between pages.
- Browser actions run in one connected view. Keep independent navigation
  local unless views should follow each other. A selection can change
  without a shared revision change. Resolve it to IDs before editing.
  Keep unsent text, hover and unfinished gestures private to each view.

## Give the agent the same controls

Register `gptel.action(name, description, fn)` handlers at startup. Choose
app-specific names such as `app.moveCards`. Reserve `chat.`, `runner.` and
`canvas.screenshot` for the host. Describe each action's effect, argument
object, types, units, limits, scope and result so a later agent can use it
from `actions` alone. You have up to 128 app actions, names up to 100
characters and descriptions up to 1,024 characters.

- Use the same validated function for the UI and the agent. Cover view
  changes as well as data edits. Translate gestures into intent, e.g.
  move by ID, destination and position. Avoid simulated clicks, arbitrary
  code execution and raw state replacement as ways to operate the app.
- Check IDs, values and preconditions against current data. Reject stale
  targets with an actionable error. For bulk edits, validate the entire
  set before committing. Await the change, then return a small JSON result
  with affected IDs, resulting values and revision. Make destructive
  changes reviewable or reversible. Keep user-only gestures and approvals
  such as chat submission out of agent actions.
- Use native controls for forms, SVG for individually selectable shapes
  and a drawing surface for dense ink. For dragging, preview locally,
  commit on release, handle cancellation and offer a keyboard alternative.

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

With a PNG-capable model, check the rendered layout using the Canvas tool
with `{"action":"screenshot","id":"APP_ID"}`. The host captures the current
app viewport. Never implement capture or call `canvas.screenshot` from app
code. Text fields are masked. Mark other sensitive elements `data-private`.
This only affects the image. Keep private content out of shared state,
action results and error messages as well.

Review the layout for a narrow WebKit split and a wide browser. Let tools
wrap or collapse before shrinking content. Check icon alignment, long
labels, overflow and keyboard access. If you have no visual preview, review
the HTML and CSS and say what remains unverified. If swapping the title
would make the design fit any app, revisit the layout around the main task.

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

In this unstyled 30-minute agenda, “How much time is left?” depends on
defaults even when shared state is empty. “Shorten the selected part”
also needs the local selection. Both answers come from the same function
that drives the display.

```html
<!doctype html>
<meta name="viewport" content="width=device-width, initial-scale=1">
<label>Part <select>
  <option value="demo">Demo</option>
  <option value="questions">Questions</option>
</select></label>
<label>Minutes <input type="range" min="0" max="30"></label>
<output aria-live="polite"></output>
<script>
  const part = document.querySelector("select");
  const slider = document.querySelector("input");
  const status = document.querySelector("output");
  const valid = n => Number.isInteger(n) && n >= 0 && n <= 30;
  let saveError;
  function context() {
    const {value, revision} = gptel.state;
    const demo = valid(value.demo) ? value.demo : 20;
    const questions = valid(value.questions) ? value.questions : 10;
    return {revision, selected: part.value, minutes: {demo, questions},
            remaining: 30 - demo - questions, saveError};
  }
  function render() {
    const {selected, minutes, remaining} = context();
    slider.value = minutes[selected];
    status.textContent = slider.value + " min · " + Math.abs(remaining)
      + (remaining < 0 ? " min over" : " min left");
    if (saveError) status.textContent += " · " + saveError;
  }
  function checkPart(id) {
    if (id !== "demo" && id !== "questions") throw Error("Unknown part");
  }
  function selectPart({id}) {
    checkPart(id);
    part.value = id;
    render();
    return context();
  }
  async function setMinutes({id, minutes, revision}) {
    checkPart(id);
    if (!valid(minutes)) throw Error("Expected integer minutes from 0 to 30");
    if (revision !== undefined && revision !== gptel.state.revision)
      throw Error("Agenda changed. Read app.context again.");
    await gptel.state.patch({[id]: minutes});
    if (saveError) { saveError = undefined; render(); }
    return {id, ...context()};
  }
  gptel.action("app.context",
    "Read {} for selected ID, minutes by part, remaining minutes (negative if over), revision and any save error", context);
  gptel.action("app.selectPart",
    "Select {id} in this view (demo or questions) and return context", selectPart);
  gptel.action("app.setMinutes",
    "Set {id, minutes, revision?} for demo or questions, integer 0–30. Optional expected revision. Returns id and context", setMinutes);
  part.onchange = () => selectPart({id: part.value});
  slider.onchange = () => setMinutes({id: part.value, minutes: slider.valueAsNumber})
    .catch(error => { saveError = error.message; render(); });
  gptel.state.watch(render);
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

The host provides a chat picker and an **Ask agent** composer. Attached
apps default to their chat and standalone apps prompt for one. The user
can switch chats in either case. The host routes sends and drafts and
applies the receiving chat's approval settings. Leave the picker,
destination and confirmation prompts to the host. A different chat gets
access to this app for the submitted turn. Make any in-app reply possible
in that turn through a browser action or a shared state key.

Add a custom control only when it supplies useful context, such as
**Explain selected rows**. Include the relevant IDs, revision and question
so another chat can find those rows even if the selection changes. Hide
chat controls when `gptel.chatAvailable` is false and keep local work usable.
Make one chat call directly in the user's click or Enter handler, before
waiting for asynchronous work. Never send on load, during render, from an
agent action or in a retry loop.

- For review in Emacs, offer `await gptel.call("chat.draft", {message, revision: gptel.state.revision})`.
  Describe the user's selection in `message` (up to 4,096 characters).
  A successful draft is still unsent.
- For a separate, explicit send control use
  `await gptel.call("chat.send", {message})`. Limit messages to 4,096
  characters. Include the action or state key where the reply belongs.
  Success means submission only. For a user-requested image attachment,
  a PNG data URL in `image` requires explicit opt-in, a compatible model,
  at most 1 MiB decoded and at most 4,096 pixels per side.
- Preserve input on rejection and edits made while waiting. Never turn
  a declined draft into a send. Treat all imported data and results as
  untrusted. Do not rely on file links to transfer attachments.

## Choose the lifetime and deliver the app

1. Keep CSS, scripts and assets inline. No external fetches, remote
   dependencies, browser storage, credentials, shell access or separate
   server. Keep HTML within 2 MiB and shared state within 1 MiB.
2. Call Canvas `create` once with `title` and the complete `html`. Set
   `lifetime` to `"one-shot"` for a temporary app or `"persistent"`
   to save source and shared state across sessions. Omit it when the
   user has no preference. The result reports the effective lifetime.
   Persistent apps save locally in plaintext. A one-shot app skips the
   Canvas library, but ordinary chat history may still include the source.
3. Use `open` with the returned `id`. Compare `actionNames` with the
   operations you planned. The built-in `canvas.screenshot` can appear
   before your handlers. Check `actions` on that ID for descriptions
   and errors, retrying if registration is pending. Use `invoke` with
   the advertised read action and JSON-string `data` (e.g. `"{}"`).
   Can you answer a real follow-up from the result, including on first
   load? Check for missing context and controls across the whole app.
4. Trace a handoff to a fresh chat. After a user change, can the agent
   identify the target, perform the next step by ID and read back the
   displayed result without source access or Emacs actions? Exercise
   writes only on disposable test data or as part of the requested work.
   After a timeout or conflict, read again before retrying. Never change
   user data just to test.
5. If a handler fails or a major operation is missing, fix the
   same app. Use `read` for the source `version`, then `edit` with unique
   `old` and replacement `new` strings in JSON-string `data`, or `update`
   with complete `html`. Pass the version you read. Verify registration
   and repeat the read after reload.

Report the lifetime, any limits or unverified behavior, and an example
question and action the user can try in chat. Never self-grant access or
expose private launch URLs or keys.
