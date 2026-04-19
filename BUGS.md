# Known Bugs

## Critical

### 1. Duplicate events for velocity deltas
**File:** `ts/core.ts:126-146`

`samplesToEvents` iterates `toNew()` AND `toDelta()`, but `toNew()` in `delta.ts` already includes delta entries (keys whose value changed). So a velocity change emits two noteOn events at the same tick — one from each iterator. This produces spurious zero-length intervals downstream and doubled notes.

### 2. Crash on single-track MIDI files
**File:** `ts/core.ts:339`

`processMidiToEvents` defaults `trackIndex` to `1`. A format-0 MIDI has only one track, so `midi.tracks[1]` is `undefined` and `trackAbsoluteTime(undefined)` throws.

## High

### 3. Echos get truncated
**File:** `ts/core.ts:359`

`sample()` stops at `endTime`, but `echos` adds content at `t + delay` past the end. The last `delay` ticks of echoed material are never sampled, silently truncating the tail of the effect.

### 4. Last tick never sampled
**File:** `ts/core.ts:89-99`

The loop condition `t < end - rate + 1e-9` means with `rate=1` the final tick is skipped. Notes sounding at that tick don't get their final noteOff in the event stream.

## Medium

### 5. Compile validation only catches syntax errors
**File:** `app/Remixer.tsx:374-381`

The `useEffect` calls `compileTransform()` to validate, but that only creates the wrapper — it never calls the user's function body with real arguments. So `return 42;` shows green "ok" in the editor bar but throws when actually played. Only syntax errors are caught during validation.

### 6. `//` in strings renders as a comment
**File:** `app/CodeEditor.tsx:47-56`

`const url = "https://example.com"` highlights everything from `//example.com"` onward as grey comment text. The comment detector uses a naive `line.indexOf("//")` without checking whether the `//` is inside a string literal.

### 7. Race on rapid play clicks
**File:** `app/Remixer.tsx:436`

`setPlaying(true)` fires synchronously before the `setTimeout`. If the user double-clicks fast, the second click sees `player.isPlaying() === false` (because the timeout hasn't called `player.play()` yet) and starts a second playback.

### 8. All notes scheduled synchronously
**File:** `app/player.ts:83-95`

For transforms that produce tens of thousands of intervals (e.g. flicker with a small period), the `for` loop calling `piano.start()` blocks the main thread for the entire schedule. No chunking or yielding.

## Low

### 9. Download filename stale after edits
**File:** `app/Remixer.tsx:482`

`outName` uses `${effect}` (the last clicked preset name), not "custom", even if the user rewrote the code entirely. The filename misrepresents the content.

### 10. Tab cursor restoration fragile
**File:** `app/CodeEditor.tsx:134`

Uses `requestAnimationFrame` to restore the cursor position after inserting spaces for Tab. This may fire before React flushes the new textarea value under concurrent rendering, snapping the cursor to the wrong position.

### 11. `formatBpm(0)` produces "Infinity bpm"
**File:** `app/Remixer.tsx:198`

A malformed MIDI with `microsecondsPerBeat = 0` in a setTempo event causes division by zero, displaying "Infinity bpm".

### 12. Extra ArrayBuffer copy in download
**File:** `app/Remixer.tsx:203-215`

`new Blob([bytes])` works directly with a `Uint8Array`. The intermediate `new ArrayBuffer` + `.set()` is unnecessary and doubles peak memory usage for the output file.
