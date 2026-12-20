# Recording snapshots: implementation plan

Status: proposed (2026-12-20). Line references are against `1c1c024c`.

## Goal

A browser crash during a lecture must not lose the recording or the whiteboard
annotations. Today it loses both:

1. The recorder keeps the whole video in the tab's memory until it stops
   (`recorder.start()` without a timeslice, `explain.js:791`). At stop the page
   holds it several times over: the chunk array, the joined Blob, the local
   download and the upload. A long recording with camera or video content can
   exhaust the tab's memory. The tab crashes and the recording is gone.
2. Slide timings exist only in memory until stop.
3. Annotations reach the disk only through the Save button, the end of a
   recording, or `beforeunload` with autosave on. A crash fires no
   `beforeunload`, so everything drawn since the last save is lost.

Target state:

- Every 15 s, the browser writes the recorded video as a new file into its own
  disk storage (OPFS). Tab memory holds at most one piece.
- Slide timings are written to OPFS at every slide change.
- At stop, the recording is uploaded from disk. The snapshots are deleted only
  after the upload succeeded.
- After a crash, opening the deck offers to upload, download or discard the
  interrupted recording.
- Annotations are written to OPFS shortly after each change. After a crash,
  opening the deck offers to restore them.

Constraints (decided):

- Decks are always presented from the local Decker dev server
  (`decker --server` or `decker serve`). Other web servers are not supported.
- Recovery works only in the same browser profile at the same origin.
  `http://localhost:8888`, `http://127.0.0.1:8888` and other ports are different
  origins with separate storage.
- Annotations are snapshotted only locally. Saving them to the server stays as
  it is: the Save button, the end of a recording, and `beforeunload` with
  autosave.
- No server changes. The final upload uses today's `/replace/*`, `/append/*`
  and PUT routes. One build change: a `projectId` in the deck meta (step 0).
- Everything is a plain OPFS file, written from scratch with `createWritable()`.
  No worker, no IndexedDB, no appending to files.
- `snapshots.js` is generic file storage and knows nothing about any plugin.
  Each plugin owns the names and the meaning of its files.
- Recording stays Chrome-only, as today.
- One owner tab per store. A deck may be open in several tabs, but only the
  tab that claimed a plugin's store writes to it or offers its recovery
  (1.2). The first tab that draws or records claims it, not the first that
  opens the deck. Leftovers are offered only at page load (1.2). The speaker
  view's iframes use no snapshots (1.2).

--------------------------------------------------------------------------------

## Snapshot layout

```
decker-snapshots/                                 snapshots.js
  52b86dd7f/                                      snapshots.js: one folder per project
    lectures/03-lighting-deck/                    snapshots.js: one folder per deck
      whiteboard/                                 snapshots.js: one folder per plugin
        annotations.json                          whiteboard.js
      explain/                                    explain.js: a running or interrupted recording
        meta.json                                 { "mode": "APPEND", "offset": 1834.2, "startedAt": 1766230000000 }
        times.json                                the complete -times.json
        00000.webm                                one piece per 15 s
        00001.webm
        ...
```

### Folders (snapshots.js)

- **Project folder**: `Decker.meta.projectId`, a hash of the project's
  absolute path (step 0). OPFS storage belongs to the origin, not to the
  project. Courses served one after another on the default port share it.
  Without this folder, recovery could offer a recording of one course in
  another and upload it there.
- **Deck folder**: the page's URL path without `.html`, percent-decoded. Each
  path segment becomes a folder. This works for any page, not only decks, and
  needs no knowledge of Decker's file suffixes.
- **Plugin folder**: the name the plugin passes to `snapshotStore()`, by
  convention its plugin id. A plugin sees only its own folder for the current
  deck, so plugins cannot collide with each other or with other decks. The
  plugin folder is flat: plugins store files, not subfolders.

### Files (plugins)

- **whiteboard.js**: `annotations.json`, the same content as the server's
  `-annot.json`.
- **explain.js**: one recording per deck, directly in its plugin folder.
  There is never more than one, because an interrupted recording must be
  resolved before the next one starts (2.1). No ids and no status field are
  needed.
  - `meta.json`: the mode (`REPLACE` or `APPEND`), the APPEND offset in
    seconds (the old recording's end, `recordingResumeTime`, `:651`; 0 for
    REPLACE) and the start time. It is written first and marks the
    recording: while it exists, the recording has not been uploaded. Whether
    it is still running in some tab or was interrupted is told apart by the
    store's ownership (1.2), not by a file.
  - `times.json`: the complete `-times.json`.
  - `00000.webm`, `00001.webm`, …: five digits padded with zeros, so that they
    sort correctly by name. 99,999 pieces × 15 s is about 17 days.
  - When the recording is done, `store.clear()` removes the whole folder. If a
    crash interrupts this, leftover pieces without `meta.json` are not offered,
    and the next recording clears them before it starts.

### Lifecycle

| When | Plugin | What happens |
|---|---|---|
| Recording starts | explain | Clear the folder, then write `meta.json` and `times.json`. |
| Every 15 s | explain | Write the next `NNNNN.webm`, rewrite `times.json`. |
| Slide change, pause, resume | explain | Rewrite `times.json`. |
| Stop, upload succeeded | explain | Clear the folder. |
| Opening the deck, once the tab is visible | explain | If `meta.json` exists and the claim succeeds, the recording was interrupted: recovery dialog (step 4). |
| 2 s after an annotation change | whiteboard | Rewrite `annotations.json`. The first write claims the store. |
| Annotations saved to the server | whiteboard | Remove `annotations.json` and release the store. |
| Opening the deck, once the tab is visible | whiteboard | If `annotations.json` exists and the claim succeeds: restore check (5.5). |

### Why writing whole files

- `createWritable()`, `write()`, `close()`: the new content replaces the file
  only on `close()`. A crash during a rewrite leaves the previous version of
  `times.json` or `annotations.json` intact. A crash during a file's first
  write leaves an empty file: `getFileHandle(name, { create: true })` creates
  it at once, the content arrives only on `close()`. Readers therefore treat
  an empty or unparsable JSON file as missing, and an empty piece as missing
  (2, 4.1, 5.5).
- Appending to one video file instead would copy the whole file on every save,
  because `createWritable({ keepExistingData: true })` starts from a copy of
  the existing file.
- Pieces need no buffering code: the recorder delivers one Blob per 15 s, and
  that Blob is written as one file.

### Browser support

`createWritable()` is available in Chrome 86, Firefox 111 and Safari 26 (macOS
and iOS). OPFS itself is older. `snapshots.js` checks
`FileSystemFileHandle.prototype.createWritable` once and stays off where it is
missing, e.g. on iPads that cannot update to iPadOS 26. The Web Locks API
(`navigator.locks`, for ownership) is older still: Chrome 69, Firefox 96,
Safari 15.4.

Both need a secure context: `localhost`, `127.0.0.1` or HTTPS. On other HTTP
addresses, e.g. `http://0.0.0.0:8888` (which `decker.js` treats like
`localhost`) or a LAN address, `getDirectory` and `navigator.locks` do not
exist, and snapshots are off. Recording loses nothing there:
`getDisplayMedia` needs a secure context too, so it does not work there
today. The whiteboard works as before, without snapshots.

--------------------------------------------------------------------------------

## Step 0 — Project id in the deck meta

`addPathInfo` (`Reader/Markdown.hs:233`) already adds `projectPath`,
`supportPath` and `documentPath` to every page's meta. It also adds
`projectId`:

```haskell
projectId <- liftIO $ hash9String <$> Dir.getCurrentDirectory
-- ...
addMetaField "projectId" projectId
```

- `hash9String` (`Filter/Util.hs:161`): the first 9 hex digits of the MD5 of
  the path. The same scheme already names the transient directory
  (`Internal/Common.hs:109`).
- The working directory is the project root: `findProjectRoot` (nearest
  ancestor with `decker.yaml` or `.git`) or `--project-dir`, set by
  `setProjectDirectory` (`Project/Project.hs:206`). `getcwd` resolves symlinks.
- The id reaches the client through the meta JSON (`Writer/Layout.hs:102`) as
  `Decker.meta.projectId`. No absolute path appears in the published output.

Consequences:

- Two clones of a course at different paths get different ids, so their
  snapshots stay apart.
- Moving or renaming the project directory changes the id after the next
  build. Snapshots under the old id stay in OPFS but are no longer offered.
  Resolve interrupted recordings before moving a project.
- The id is fixed at build time. A copied project, including `public/`, keeps
  the old id until its decks are rebuilt.

Test (manual; `addPathInfo` is internal and runs in `Action`): build a deck,
then compare `projectId` in its meta JSON with
`printf %s "$PWD" | md5 | cut -c1-9`, run in the project root.

--------------------------------------------------------------------------------

## Step 1 — Snapshot module

New file `support/js/snapshots.js`, an ES module next to `media-a11y.js` and
`color-scheme.js`. Plugins import it as `../../js/snapshots.js`. About 80–100
lines.

### 1.1 API

```js
import { snapshotStore, storageEstimate } from "../../js/snapshots.js";

const store = await snapshotStore("whiteboard");   // null if unavailable

await store.claim();                               // true if this tab owns the store
store.release();                                   // give up ownership
store.owned;                                       // true while this tab owns the store
await store.write("annotations.json", blob);       // whole file, atomic; owner only
const file = await store.read("annotations.json"); // File | undefined
const names = await store.list();                  // file names, [] if none
await store.remove("annotations.json");            // one file, missing is fine; owner only
await store.clear();                               // the whole plugin folder; owner only
await store.settled();                             // all pending writes done
store.path;                                        // "52b86dd7f/lectures/03-lighting-deck/explain",
                                                   // unique per project, deck and plugin

const { quota, usage } = await storageEstimate();  // navigator.storage.estimate()
```

Names are plain file names in the plugin folder, without `/`. `write` creates
the folders on first use. `clear` waits for pending writes, then removes the
plugin folder with `removeEntry(name, { recursive: true })`.

### 1.2 Responsibilities

- **Folders**: the root `decker-snapshots/`, the project folder, the deck
  folder and the plugin folder, as described in the layout.
- **Availability**: `snapshotStore()` returns `null` if `createWritable` or
  `navigator.locks` is missing (also outside a secure context, see Browser
  support), the page is a PDF export (`print-pdf` in the query), the page is
  one of the speaker view's iframes (`receiver` in the query, the same test as
  `Reveal.isSpeakerNotes()`), `Decker.meta.projectId` is missing (a deck
  built by an older Decker; rebuild it), or `navigator.storage.getDirectory()`
  throws (`SecurityError` when the user blocks site data). The speaker view
  loads the deck in iframes with all plugins. Without the `receiver` check
  they would show the recovery dialogs too, and the whiteboard there could
  overwrite the snapshot with the server's older annotations.
- **Ownership**: one tab at a time owns a store, through a Web Lock named
  `store.path`. `claim()` takes it with `ifAvailable: true` and keeps it until
  `release()` or until the tab closes or crashes; the browser then frees it.
  It returns `true` if this tab owns the store, also when it already did, and
  `false` if another tab does. `store.owned` tells whether this tab owns it,
  without claiming. `write`, `remove` and `clear` reject unless this tab owns
  the store; they do not claim on their own, so every plugin decides when it
  claims. `read` and `list` need no ownership.

  ```js
  claim() {
    this.claiming ??= new Promise((resolve) =>
      navigator.locks.request(this.path, { ifAvailable: true }, (lock) => {
        resolve(lock !== null);
        if (lock) return new Promise((r) => (this.unlock = r));
      })
    ).then((owned) => owned || ((this.claiming = null), false));
    return this.claiming;
  }
  release() { this.unlock?.(); this.unlock = this.claiming = null; }
  get owned() { return Boolean(this.unlock); }
  ```

  Claiming lazily, not when the store is opened, gives ownership to the tab
  that actually draws or records. A preview tab opened earlier and forgotten
  blocks nothing.
- **Restore at load** (a rule for the plugins): a plugin looks for a previous
  owner's leftovers only at page load. If there are any, it claims the store
  and asks the user (4.1, 5.5). The check waits until the tab is visible
  (`document.visibilityState`, otherwise the next `visibilitychange`). After a
  browser crash, Chrome reloads all restored tabs, background tabs included;
  without the wait, a preview tab the presenter is not looking at could claim
  the store and hide the dialog, while the visible tab gets none, and for
  explain refuses to record. Hidden tabs claim nothing. After the check, a
  plugin keeps ownership only if it now has data of its own to protect
  (5.5); otherwise it releases. Its entry point waits for this: explain's
  `setupRecorder` (`R`) and whiteboard's `enableWhiteboard` (`W`, drawing)
  wait for a plugin-local promise `restored`, which resolves when the check,
  the dialog and any recovery upload are done. Until then, `R` and `W` flash
  "Restoring…" and do nothing else. Nothing is written before these entry
  points run, so no store is claimed before its check. A claim later in the
  page's life that finds leftovers (the owning tab closed or crashed in the
  meantime) leaves them alone and releases the store (2.1, 5.3); a reload
  offers them. Presenter mode itself is not blocked: it writes nothing.
- **Write order**: writes to the same path never overtake each other. While a
  write to a path is running, further writes to it are not queued one by one:
  only the newest content is kept and written next. The promise of every write
  resolves once its content, or newer content for the same path, is on disk.
  Writes to different paths are independent. `remove` waits for pending
  writes to its path, and `clear` for all pending writes of the store, so a
  write still running cannot recreate a removed file.
- **Persistence**: on the first write of the page, request
  `navigator.storage.persist()`. Without it, the browser may evict the origin's
  storage under disk pressure. Log the result, but show no warning: Chrome
  refuses for most sites without high engagement, so `false` says little.
  Not earlier: Firefox asks the user, and every viewer of a published deck
  opens the stores. Only presenters write: recording runs in presenter mode
  (`setupRecorder` switches it on, `explain.js:550`), and drawing needs it,
  since `enableWhiteboard` returns without it (`whiteboard.js:674`). The
  whiteboard's keyboard shortcuts work for everyone, but cannot enable
  drawing. Reads create no folders, so viewers leave no trace and see no
  prompt.
- **Disk-backed reads**: `read` returns a `File` backed by disk. Joining such
  files with `new Blob(files)` loads nothing into memory, and `fetch` streams
  the result from disk.

### 1.3 Tests

Manual (no browser test harness yet). List the snapshots in the DevTools
console:

```js
async function ls(dir, indent = "") {
  for await (const [name, h] of dir.entries()) {
    console.log(indent + name, h.kind === "file" ? (await h.getFile()).size : "");
    if (h.kind === "directory") await ls(h, indent + "  ");
  }
}
await ls(await (await navigator.storage.getDirectory()).getDirectoryHandle("decker-snapshots"));
```

--------------------------------------------------------------------------------

## Step 2 — Recorder writes snapshots

All in `explain.js`. The plugin opens `snapshotStore("explain")` at init and
owns all file names in its folder:

```js
const pieceName = (n) => `${String(n).padStart(5, "0")}.webm`;

async function recordedVideo(store) {
  const files = [];
  for (let n = 0; ; n++) {
    const file = await store.read(pieceName(n));
    if (!file?.size) break;
    files.push(file);
  }
  return new Blob(files, { type: "video/webm" });
}
```

`recordedVideo` joins the pieces up to the first one that is missing or empty.
A failed write leaves a piece missing or empty; joining the pieces after it
would leave a hole in the WebM stream, so they are dropped instead.

### 2.1 Recording

- `startRecording` (`:609`): if the store is `null`, refuse to start with a
  message. There is no second, in-memory code path.
- While `uploading` is set, `startRecording` refuses: "The last recording is
  still being uploaded." This is the upload at stop in this tab, which still
  owns the store, so the claim below would succeed. `setupRecorder` refuses
  too, so that no screen sharing is requested for nothing.
- Then it claims the store. If the claim fails, it refuses: "Another tab of
  this deck is recording or recovering a recording." If `meta.json` exists
  after the claim, the owning tab closed or crashed after this page was
  loaded, or the user chose Later (4.3): release and refuse with "An
  interrupted recording of this deck is waiting. Reload the page to upload or
  discard it." It must be resolved first, otherwise an APPEND recording's
  `times.json` could be uploaded after newer timings, and the new recording
  would overwrite its files.
- The tab keeps ownership through recording and upload. Cancel in the
  APPEND/REPLACE dialog, or any other abort before the recording starts (e.g.
  an error while asking the server), releases it.
- Check `storageEstimate()` and warn if less than 2 GB are available. This
  also catches private windows, which have small quotas and discard their
  storage on close.
- After the APPEND/REPLACE dialog (if shown), `store.clear()`, then write
  `meta.json` and `times.json`. `times.json` holds the existing intervals for
  APPEND and `[]` for REPLACE. Wait for both before `recorder.start`, so that
  no piece exists without `meta.json`.
- `meta.json` holds the mode chosen at start. APPEND is only offered when the
  server has fragments and `-times.json` (`:625`). `onstop` and recovery use
  the stored mode; the second check in `onstop` (`:742-745`) goes away.
- `recorder.start(15000)` instead of `recorder.start()` (`:791`).
- `ondataavailable` (`:667`): write `e.data` as `pieceName(n++)` instead of
  `blobs.push`, and rewrite `times.json` (2.2). Remove `blobs` (`:25`,
  `:614`).
- A failed write (e.g. `QuotaExceededError`): alert, then
  `uiState.transition("stop")`. What was written stays in the snapshots.
- `pauseRecording`: call `recorder.requestData()` before `recorder.pause()`,
  so the seconds before a pause are written right away.
- Known limitation: the current piece (up to 15 s) exists only in memory.
  Closing the tab while recording, after confirming the prompt, loses it.
  `recorder.requestData()` on `visibilitychange` to hidden would hand it over,
  but a write started during unload is not guaranteed to finish, so the plan
  does not rely on it.

### 2.2 Timing snapshots

- Add `Timing.snapshot()`: a copy of `timeIntervals` with the open interval's
  `timeOut` set to `timeStamp()`. `finish()` uses it too.
- `Timing.record()`, `pause()` and `resume()` rewrite `times.json` with
  `this.snapshot()`.
- `ondataavailable` rewrites it too, with every piece. Otherwise, after a
  crash, the last interval would end where it began (its `timeOut` from the
  last slide change), while the video runs on to the last piece. The recovery
  dialog would show too short a duration, and a later APPEND would start its
  timings at that too early end, shifted against the video. With the rewrite,
  timings and video end at the same moment, up to the write time.
- In APPEND mode, `timeIntervals` already starts with the old intervals, so
  `times.json` is always a complete `-times.json`.

--------------------------------------------------------------------------------

## Step 3 — Upload from the snapshots at stop

`recorder.onstop` (`:734`):

1. Rewrite `times.json` with `timing.snapshot()`, then
   `await store.settled()`. The last `dataavailable` fires before `stop`, so
   the final piece is already being written.
2. `video = await recordedVideo(store)`.
3. Upload the video first: `/replace/...` or `/append/...` as in `meta.json`.
4. Only after a 2xx response: PUT `times.json` as `-times.json`.
5. Only after both succeeded: `store.clear()`, and flash "Recording saved".
   The flash may be cut short by the reload described below.
6. Otherwise keep the snapshots and alert: "Upload failed. The recording is kept
   in this browser and offered again when you reload or reopen this deck."
7. In both cases `store.release()`, so that another tab, or this one after a
   reload, can record or recover.

Also:

- Remove the automatic downloads of the WebM and `-times.json` (`:739-740`).
  The snapshots and the server replace them. `download()` (`:598`) stays for
  the recovery dialog's Download option.
- Uploading the timings only after the video fixes the current order problem.
  Today a failed video upload leaves new timings next to the old video.
- The `beforeunload` prompt (`explain.js:1904`) also appears while the upload
  runs (items 2–5), not only while recording. Leaving then loses nothing, since
  the snapshots are cleared only after success, but it causes an unnecessary
  recovery dialog on the next visit. A flag `uploading` extends the condition.
  It is reset after `store.clear()` (item 5) or after the failure (item 6),
  never before the upload has ended.
- Live reload is blocked while this tab owns the explain store, and only
  then. The server sends a reload to all pages after every video upload
  (`Shake.hs:216-219`) and after the rebuild caused by `-times.json`. A reload
  between items 3 and 4 would abort the timings upload; a retry would then
  append the video a second time. Today `startRecording` adds
  `addReloadInhibitor(() => false)` (`:611`), which blocks reloads forever
  after the first recording and does not cover the recovery upload. Replace it
  with one inhibitor, added at init, that blocks exactly while this tab owns
  the explain store: `() => !store?.owned`. Ownership spans the start sequence
  with its APPEND/REPLACE dialog, recording, pause, the upload at stop, and
  the recovery dialog and upload at page load. One condition replaces several
  flags.
- Fix `Decker.removeReloadInhibitor` (`decker.js:74-78`) on the way, although
  the plan does not use it. It passes the function returned by `find` to
  `splice` instead of an index, so it always removes the first inhibitor. Use
  `findIndex`.
- Behavior change: the deck reloads once, about 1–2 s after each recording,
  and also after a recovery upload at page load. The rebuild caused by
  `-times.json` ends with a reload (`Shake.hs:216`) that arrives after the
  store is released. The current slide is kept (URL hash). After a recovery
  upload, `restored` has already resolved; a setup started with `R` in those
  seconds is cut off by the reload and must be started again. Accepted; today
  the permanent inhibitor hides this.
- Known limitation: if an APPEND upload reached the server but its response was
  lost, a retry appends the same video again. The recovery dialog shows the
  server's fragments, so this is visible.

### 3.1 Tests

- Record 5 min with the camera visible. The tab's memory in Chrome's task
  manager stays flat, and a new piece appears every 15 s.
- Stop: the video is uploaded, then the timings. The `explain/` folder is gone
  afterwards, and nothing is downloaded.
- Stop the server before stopping the recording: the upload fails and the
  snapshots are kept.
- Pause, wait, crash: the seconds before the pause are in the last piece.
- Stop, then close the tab during the upload: the browser asks first. Leave
  anyway and reopen: the recovery dialog offers the upload again.
- After the upload, edit the deck's Markdown: the deck reloads again.

--------------------------------------------------------------------------------

## Step 4 — Recovery dialog for recordings

All in `explain.js`.

### 4.1 When

- Only at page load (1.2), once Reveal is ready and the tab is visible: if
  `store.read("meta.json")` finds the file and `store.claim()` succeeds. If
  another tab owns the store, it is recording, uploading or showing this
  dialog, and there is no dialog here. After the dialog, and its upload if
  chosen, or after the silent clear below, `store.release()`. `restored`
  resolves when the check is done, in every case, also when there was
  nothing to offer.
- Nothing to recover: if `meta.json` is empty or unparsable, or `00000.webm`
  is missing or empty, clear the folder silently. This happens after a crash
  or a closed tab within the first 15 s, or during the first write of
  `meta.json`. Otherwise recovery would upload an empty video, and in APPEND
  mode the server would get an empty fragment. An empty or unparsable
  `times.json` with a non-empty first piece cannot occur: `times.json` is
  written before `recorder.start`.
- Not in `startRecording`. It cannot run before `restored` (`setupRecorder`
  waits for it), and it refuses while an interrupted recording is waiting
  (2.1). A recording therefore never starts while a recovery upload runs, and
  the server's answer about existing recordings (`:616-617`) is always
  current.
- `meta.json` in a store that no tab owns means interrupted: the browser
  frees ownership when the owning tab closes or crashes. Two tabs never
  recover the same recording, and no tab discards or uploads a recording that
  another tab is still writing.

### 4.2 Content

- Start time (`meta.json`), duration (the last `timeOut` in `times.json`, minus
  `offset` from `meta.json`) and size (`(await recordedVideo(store)).size`).
- The mode, in words: "will be appended to the existing recording" or "will
  replace the existing recording".
- The server's current fragments (`listRecordings`).

### 4.3 Options

- **Upload**: items 2–6 of step 3, with `uploading` set, so that neither
  reloads nor closing the tab interrupt it unnoticed. The joined pieces of a
  crashed recording lack duration and seek data, just like MediaRecorder
  output today, which the ffmpeg steps already handle. A crash loses at most
  the last 15 s.
- **Download**: save `<base>-recording.webm` and `<base>-times.json` from the
  snapshots. The snapshots are kept.
- **Discard**: confirm, then `store.clear()`.
- **Later**: keep the snapshots. Recording is refused until a reload resolves
  them (2.1).

### 4.4 Tests

- Stay on one slide for 2 min, then end the tab's process in Chrome's task
  manager while recording, and reopen the deck. The dialog shows the
  recording with the right duration (within 15 s). Upload produces a WebM
  that `decker crunch` converts, and the timings match the video.
- The same in APPEND mode: a new fragment number, and the timings continue from
  the old end.
- Upload fails (server stopped), restart the server, reopen: Upload succeeds.
- Recovery Upload in APPEND mode: the page does not reload between the video
  and the timings, and the server has exactly one new fragment.
- Open the speaker view with an interrupted recording: the dialog appears only
  in the main window.
- Open the deck in two tabs, record in one, end Chrome's process, restart
  Chrome and restore the tabs: the dialog appears in the visible tab, not in
  the background one.
- Choose Later, then press record: it refuses and asks for a reload. Reload:
  the dialog appears.
- Choose Upload and press `R` during the upload: "Restoring…", no screen
  sharing prompt.
- Start recording, end the tab's process within 10 s, reopen: no dialog, and
  the `explain/` folder is gone.
- Record in tab A, open the deck in tab B: no dialog in B, and record in B
  refuses. End A's process, record in B: it refuses and asks for a reload.
  Reload B: B shows the dialog.
- Choose Upload in the dialog of tab A, then open the deck in tab B during the
  upload: no dialog in B.
- Open the deck in tab A, then in tab B, record in B: it works, A blocks
  nothing. After the upload, record in A: it works too.
- Serve another project on the same port: its decks show no dialog for this
  project's recording.

--------------------------------------------------------------------------------

## Step 5 — Annotation snapshots

All in `whiteboard.js`. Independent of steps 2–4; uses only step 1. The plugin
opens `snapshotStore("whiteboard")` at init and owns the file name
`annotations.json`. A tab owns the store while it has unsaved annotations:
it claims at the first write (5.3) and releases after a successful save
(5.4), or after the check at load when nothing was restored (5.5).

### 5.1 When active

When the store is not `null`, `annotationURL()` returns a URL, and the page is
not running in Electron.

### 5.2 Refactoring

- Split `annotationBlob()` (`:1043`) into `annotationJSON()`, which returns the
  string, and the Blob wrapper.
- Split the apply part of `loadAnnotations()` (`:971`) into
  `applyAnnotations(storage, { clear })`. Restoring must first empty all
  `svg.whiteboard` elements, so that strokes erased after the last save stay
  erased.
- `loadAnnotations()` keeps the server's text as `serverJSON`.

### 5.3 Snapshots

- `needToSave(true)` (`:749`) is called after a stroke ends, an erase, a clear,
  an undo and a grid toggle. It schedules a rewrite of `annotations.json` with
  `annotationJSON()` 2 s later; each further change restarts the timer.
- The file is also rewritten immediately on `slidechanged`, on
  `visibilitychange` to hidden, and on `pagehide`.
- Every write, including the timer's, happens only if there are unsaved
  changes (`unsavedAnnotations`). A page that only shows the server's
  annotations never writes a snapshot, and a timer that fires after a save
  writes nothing.
- The first write after a save, or the first at all, claims the store,
  unless this tab already owns it (after Restore, 5.5).
- If the claim fails, another tab owns the snapshots. Flash once: "Annotations
  in this tab are not backed up; this deck is open in another tab." Drawing
  and saving to the server work as before. Try to claim again at the next
  write, so that the tab takes over once the other one is closed.
- If a late claim finds `annotations.json`, the owning tab closed or crashed
  after this page was loaded and left unsaved annotations. Do not overwrite
  them: release the store and flash once: "Unsaved annotations from another
  tab exist. Reload to restore them." This tab is not backed up, and stops
  claiming, until it is reloaded.
- The file's modification time (`File.lastModified`) is the snapshot time for
  the dialog.

### 5.4 Clearing

- After a successful server save in `saveAnnotations` (`:1064`), if this tab
  owns the store and nothing changed since (`!unsavedAnnotations`): first
  `await store.remove("annotations.json")`, then `store.release()`. The order
  matters: released before the file is gone, this tab's next claim could find
  its own file and take it for another tab's leftovers (5.3). The tab has
  nothing left to protect, so another tab that draws can take over; the next
  stroke here claims again. A tab without ownership leaves the owner's file
  alone.
- Leaving the page without saving (the `beforeunload` prompt confirmed) keeps
  the file. The next visit offers it again.

### 5.5 Restore

Only at page load (1.2), after `loadAnnotations()`, once Reveal is ready and
the tab is visible. `enableWhiteboard` waits for it (`restored`):

- No file: nothing to do, and no claim.
- File exists: claim the store. If the claim fails, another tab owns it:
  nothing to do here.
- An empty or unparsable file counts as none and is removed.
- File content equals `serverJSON`: remove it silently. The save went through
  after all, e.g. the keepalive request at unload.
- Otherwise a dialog: "Unsaved annotations from 14:03 found."
  - **Restore**: `applyAnnotations(JSON.parse(text), { clear: true })`, then
    `needToSave(true)`, so the next save writes them to the server. The tab
    keeps ownership: it now has unsaved annotations.
  - **Discard**: remove the file.
- In every case but Restore, release the store after the check. A tab that
  then never draws blocks nothing; the first write claims again (5.3).

### 5.6 Tests

- Draw, wait 3 s, end the tab's process, reopen: the restore dialog appears.
  Restore brings back the strokes, and strokes erased after the last save stay
  erased.
- Draw, Save, reopen: no dialog.
- Draw and Save in tab A, then draw in tab B: B is backed up, without the
  notice. Draw in A again: now A shows the notice.
- Crash with unsaved annotations, reopen, Discard, then draw in a second tab
  of the deck: that tab is backed up, without the "not backed up" notice.
- Draw, leave the page and confirm the prompt, reopen: the dialog appears.
- PDF export: no dialog, output unchanged.
- Open a deck in Firefox without presenter mode: no storage prompt, and no
  `decker-snapshots/` folder. The first stroke in presenter mode prompts once.
- Draw in the main window with the speaker view open, change slides: the
  snapshot holds the new strokes, and the speaker view shows no dialog.
- Draw in tab A, open the deck in tab B: no dialog in B. Draw in B: the notice
  appears, and A's snapshot is unchanged. End A's process, draw in B: the
  notice asks for a reload, and A's snapshot is still unchanged. Reload B: the
  restore dialog appears.
- Safari 18 or older: no snapshots, the whiteboard works as before.

--------------------------------------------------------------------------------

## Users' guide

Section "Recording" (`users-guide/decker-users-guide.md`):

- "Making a recording": the result is no longer put into the downloads folder.
  During the recording, the browser keeps it on disk and uploads it at stop.
- New "After a crash": reopening the deck at the same address offers to
  upload, download or discard an interrupted recording, and to restore
  unsaved annotations. Recording and drawing wait until this is answered.
  After Later, recording is refused until the page is reloaded and the
  question answered.
- Requirement: the browser must not delete site data for the Decker server's
  address on close (where the setting is, see Out of scope).
- With the deck open in several tabs, only the tab that draws or records
  first is backed up.

Each PR updates the parts it changes.

--------------------------------------------------------------------------------

## Effort

Three PRs:

1. Steps 0–3: project id, snapshot module, recorder writes snapshots, upload
   at stop.
2. Step 4: recording recovery dialog.
3. Step 5: annotation snapshots. Can go before or after 2.

PRs 1 and 2 must be released together. With PR 1 alone, `startRecording`
refuses while an interrupted recording is waiting (2.1), but only PR 2 brings
the dialog that resolves it: after the first crash, recording that deck would
be blocked until the snapshots are deleted in DevTools.

--------------------------------------------------------------------------------

## Out of scope

- Recovery in another browser, another profile, or at another origin.
- Uploading during the lecture. Nothing reaches the server before stop, and
  the server keeps no partial state.
- One list of interrupted recordings for all decks, e.g. on the index page.
  Each deck offers only its own.
- Backing up several tabs of one deck at once. Only the owning tab is backed
  up (1.2).
- Cleanup of orphaned snapshots. Snapshots stay after a project is moved, a
  deck is renamed or deleted, or a recovery is postponed with Later and never
  resolved; recordings take about 200 MB per hour. Remove them by hand with
  DevTools → Application → Storage → Clear site data, which deletes all
  snapshots of the origin.
- Speech recognition captions (`speechrecognition.js`), which are not used.
- Detecting browsers that delete site data on close. Chrome: Settings →
  Privacy and security → Site settings → Additional content settings →
  On-device site data, either "Delete data sites have saved to your device
  when you close all windows" or a "Delete data when you close all windows"
  exception for the site. Firefox: Settings → Privacy & Security → "Delete
  cookies and site data when Firefox is closed". The snapshots are then lost
  on close, possibly also on the restart after a crash (to be tested). No web
  API reports this setting. `persist()` is refused under it, but also for most
  other sites. The users' guide tells presenters to check it.
