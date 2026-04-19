"use client";

import {
  useCallback,
  useEffect,
  useMemo,
  useRef,
  useState,
} from "react";
import {
  eventsToIntervals,
  extractNoteIntervals,
  mappendSounds,
  mapVelocities,
  parseMidiBytes,
  processMidi,
  processMidiToEvents,
  trackAbsoluteTime,
  type Composition,
  type NoteInterval,
} from "@dsl/core";
import type { MidiData } from "midi-file";
import { MidiPlayer } from "./player";
import { CodeEditor } from "./CodeEditor";

// ---------- design tokens ----------
const ACCENT = "#117a3d";
const ACCENT_BRIGHT = "#1aa84f";
const ACCENT_GLOW = "rgba(17, 122, 61, 0.18)";
const INK = "#0a0a0a";
const MUTED = "#737373";
const HAIRLINE = "#0a0a0a";
const FAINT_GRID = "#f0f0f0";

// ---------- effect catalog ----------

type EffectName =
  | "identity"
  | "flicker"
  | "reversed"
  | "echos"
  | "flange"
  | "loop";

const EFFECT_LABELS: Record<EffectName, string> = {
  identity: "identity",
  flicker: "flicker",
  reversed: "reversed",
  echos: "echos",
  flange: "flange",
  loop: "loopAt",
};

const EFFECT_DESCRIPTIONS: Record<EffectName, string> = {
  identity: "no transform",
  flicker: "on/off slices",
  reversed: "play backward",
  echos: "delayed copy",
  flange: "time wobble",
  loop: "repeat window",
};

// Real JS source for each preset transform. Each string is the *body* of
//   (base, endTime) => Composition
// so the user can edit any of it and it'll execute. Helpers `merge` and
// `quieter` are passed in as named arguments by `compileTransform` below.
const EFFECT_SOURCES: Record<EffectName, string> = {
  identity: `// pass through, no transform
return (t) => base(t);`,

  flicker: `// silence every other slice
const period = 120;
return (t) => {
  const k = Math.floor(t / period);
  return k % 2 === 0
    ? base(t)
    : new Map();
};`,

  reversed: `// play backward
return (t) => base(endTime - t);`,

  echos: `// add a delayed quieter copy
const delay = 960;
return (t) => merge(
  base(t),
  quieter(base(t - delay)),
);`,

  flange: `// sinusoidal time wobble
return (t) => {
  const d = Math.sin(t / 240) * 120;
  return base(t + d);
};`,

  loop: `// repeat a short window
const dur = 1920;
return (t) => base(t % dur);`,
};

// Helpers exposed to user code under their short names.
type MidiSoundMap = Map<number, number>;
const merge = (a: MidiSoundMap, b: MidiSoundMap): MidiSoundMap =>
  mappendSounds(a, b);
const quieter = (s: MidiSoundMap, factor = 1 / 3): MidiSoundMap =>
  mapVelocities(s, (v) => Math.floor(v * factor));

// Compile a user-edited source string into a transform. The source is
// treated as the function body of `(base, endTime) => Composition`, with
// `merge` and `quieter` injected as named arguments. Throws on syntax or
// runtime errors; the caller surfaces the message in the UI.
function compileTransform(
  source: string,
): (base: Composition, endTime: number) => Composition {
  // eslint-disable-next-line @typescript-eslint/no-implied-eval
  const fn = new Function(
    "base",
    "endTime",
    "merge",
    "quieter",
    source,
  ) as (
    base: Composition,
    endTime: number,
    merge: typeof mergeRef,
    quieter: typeof quieterRef,
  ) => Composition;
  return (base, endTime) => {
    const result = fn(base, endTime, merge, quieter);
    if (typeof result !== "function") {
      throw new Error("transform must return a function (t) => sounding map");
    }
    return result;
  };
}
// Re-aliases so the typeof in the cast above resolves to the same function
// signatures, without making the named exports look unused above.
const mergeRef = merge;
const quieterRef = quieter;

// ---------- file metadata ----------

type FileMeta = {
  fileName: string;
  byteLength: number;
  ticksPerBeat: number;
  numTracks: number;
  noteCounts: number[];
  trackIntervals: NoteInterval[][];
  trackEndTicks: number[];
  microsecondsPerBeat: number;
};

function findTempo(midi: MidiData): number {
  for (const track of midi.tracks) {
    for (const event of track) {
      if (event.type === "setTempo") return event.microsecondsPerBeat;
    }
  }
  return 500_000; // 120 BPM
}

function summarize(file: File, bytes: Uint8Array): FileMeta {
  const midi = parseMidiBytes(bytes);
  const trackIntervals = midi.tracks.map((track) =>
    extractNoteIntervals(trackAbsoluteTime(track)),
  );
  const trackEndTicks = midi.tracks.map((track) => {
    const abs = trackAbsoluteTime(track);
    return abs.reduce((m, e) => Math.max(m, e.time), 0);
  });
  return {
    fileName: file.name,
    byteLength: bytes.length,
    ticksPerBeat: midi.header.ticksPerBeat ?? 480,
    numTracks: midi.tracks.length,
    noteCounts: trackIntervals.map((iv) => iv.length),
    trackIntervals,
    trackEndTicks,
    microsecondsPerBeat: findTempo(midi),
  };
}

function formatClock(seconds: number): string {
  if (!Number.isFinite(seconds) || seconds < 0) return "00:00";
  const m = Math.floor(seconds / 60);
  const s = Math.floor(seconds % 60);
  return `${m.toString().padStart(2, "0")}:${s.toString().padStart(2, "0")}`;
}

function formatDuration(seconds: number): string {
  if (!Number.isFinite(seconds) || seconds < 0) return "—";
  const m = Math.floor(seconds / 60);
  const s = Math.floor(seconds % 60);
  return `${m.toString().padStart(2, "0")}:${s.toString().padStart(2, "0")}`;
}

function formatBpm(microsPerBeat: number): string {
  if (!microsPerBeat || !Number.isFinite(microsPerBeat)) return "— bpm";
  const bpm = 60_000_000 / microsPerBeat;
  return `${Math.round(bpm)} bpm`;
}

function downloadBytes(bytes: Uint8Array, filename: string) {
  // Cast to BlobPart: Blob accepts Uint8Array at runtime, but recent
  // lib.dom types reject Uint8Array<ArrayBufferLike> because its buffer
  // *could* be a SharedArrayBuffer (ours isn't).
  const blob = new Blob([bytes as BlobPart], { type: "audio/midi" });
  const url = URL.createObjectURL(blob);
  const a = document.createElement("a");
  a.href = url;
  a.download = filename;
  document.body.appendChild(a);
  a.click();
  a.remove();
  URL.revokeObjectURL(url);
}

// ---------- piano roll ----------

const NOTE_NAMES = ["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"];
function noteName(midi: number): string {
  const octave = Math.floor(midi / 12) - 1;
  return `${NOTE_NAMES[midi % 12]}${octave}`;
}

// Canvas-backed piano roll. SVG melted at ~10k+ rects (each <rect> becomes a
// real DOM node and React reconciles all of them); canvas paints 100k+ rects
// in tens of ms. Scales to whatever container width × 220px CSS, accounting
// for devicePixelRatio so retina displays stay sharp.
function PianoRoll({ intervals }: { intervals: NoteInterval[] }) {
  const canvasRef = useRef<HTMLCanvasElement>(null);
  const containerRef = useRef<HTMLDivElement>(null);

  useEffect(() => {
    const canvas = canvasRef.current;
    const container = containerRef.current;
    if (!canvas || !container) return;

    const draw = () => {
      const dpr = window.devicePixelRatio || 1;
      const cssW = container.clientWidth;
      const cssH = container.clientHeight;
      if (cssW === 0 || cssH === 0) return;

      // Resize the backing store only when the CSS size changes.
      const wantW = Math.round(cssW * dpr);
      const wantH = Math.round(cssH * dpr);
      if (canvas.width !== wantW || canvas.height !== wantH) {
        canvas.width = wantW;
        canvas.height = wantH;
        canvas.style.width = `${cssW}px`;
        canvas.style.height = `${cssH}px`;
      }

      const ctx = canvas.getContext("2d");
      if (!ctx) return;
      // Reset transform; everything below is in CSS pixels.
      ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
      ctx.clearRect(0, 0, cssW, cssH);

      // Faint grid.
      ctx.strokeStyle = FAINT_GRID;
      ctx.lineWidth = 1;
      for (let i = 0; i <= 10; i++) {
        const y = Math.round((i * cssH) / 10) + 0.5;
        ctx.beginPath();
        ctx.moveTo(0, y);
        ctx.lineTo(cssW, y);
        ctx.stroke();
      }
      for (let i = 0; i <= 8; i++) {
        const x = Math.round((i * cssW) / 8) + 0.5;
        ctx.beginPath();
        ctx.moveTo(x, 0);
        ctx.lineTo(x, cssH);
        ctx.stroke();
      }

      if (intervals.length === 0) return;

      // Bounds via explicit loops; spreading 100k+ args into Math.min crashes
      // V8 ("Maximum call stack size exceeded").
      let minPitch = 127;
      let maxPitch = 0;
      let maxTick = 0;
      for (const iv of intervals) {
        if (iv.note < minPitch) minPitch = iv.note;
        if (iv.note > maxPitch) maxPitch = iv.note;
        if (iv.end > maxTick) maxTick = iv.end;
      }
      const pitchRange = Math.max(1, maxPitch - minPitch);

      const padTop = 14;
      const padBottom = 14;
      const usableH = cssH - padTop - padBottom;
      const xScale = cssW / Math.max(1, maxTick);

      // Cheap pseudo-glow: semi-transparent green rect, 5px tall, slightly
      // above the ink. Skip when the roll is dense enough that the glow
      // wouldn't be visible anyway and would just cost time.
      if (intervals.length < 8000) {
        ctx.fillStyle = ACCENT_BRIGHT;
        ctx.globalAlpha = 0.55;
        for (const iv of intervals) {
          const x = iv.start * xScale;
          const w = Math.max(2, (iv.end - iv.start) * xScale);
          const y =
            padTop + (1 - (iv.note - minPitch) / pitchRange) * usableH;
          ctx.fillRect(x, y - 1, w, 5);
        }
        ctx.globalAlpha = 1;
      }

      // Ink layer.
      ctx.fillStyle = INK;
      for (const iv of intervals) {
        const x = iv.start * xScale;
        const w = Math.max(1, (iv.end - iv.start) * xScale);
        const y = padTop + (1 - (iv.note - minPitch) / pitchRange) * usableH;
        ctx.fillRect(x, y, w, 2);
      }
    };

    draw();
    const ro = new ResizeObserver(draw);
    ro.observe(container);
    return () => ro.disconnect();
  }, [intervals]);

  return (
    <div ref={containerRef} className="absolute inset-0">
      <canvas ref={canvasRef} className="block" />
    </div>
  );
}

// ---------- code line renderer (mockup tokenizer, copied verbatim) ----------

// ---------- the page ----------

export default function Remixer() {
  const [bytes, setBytes] = useState<Uint8Array | null>(null);
  const [meta, setMeta] = useState<FileMeta | null>(null);
  const [trackIndex, setTrackIndex] = useState<number>(0);
  const [effect, setEffect] = useState<EffectName>("flicker");
  const [customSource, setCustomSource] = useState<string>(
    EFFECT_SOURCES.flicker,
  );
  const [compileError, setCompileError] = useState<string | null>(null);
  const [busy, setBusy] = useState(false);
  const [status, setStatus] = useState<string>("idle");
  const [output, setOutput] = useState<{
    name: string;
    size: number;
    elapsedMs: number;
  } | null>(null);
  const [dragActive, setDragActive] = useState(false);
  const [playing, setPlaying] = useState(false);
  const [loadingPiano, setLoadingPiano] = useState(false);
  const [progress, setProgress] = useState({ elapsed: 0, total: 0 });
  const [transformedIntervals, setTransformedIntervals] = useState<
    NoteInterval[]
  >([]);

  const fileInputRef = useRef<HTMLInputElement>(null);
  const playerRef = useRef<MidiPlayer | null>(null);
  // Tracks whether a play() is in the window between click and the
  // deferred `player.play()` actually starting — a synchronous flag
  // React state can't provide, used to dedupe rapid double-clicks.
  const startingRef = useRef(false);

  // Tear the player (and its AudioContext) down on unmount.
  useEffect(() => {
    return () => playerRef.current?.destroy();
  }, []);

  // Validate the user's source on every keystroke; surface errors in the
  // editor's bottom bar without breaking the page. We not only compile the
  // wrapper but also *invoke* the user's function with stub arguments and
  // probe the returned composition at t=0, so mistakes like `return 42;`
  // are caught at edit time instead of at playback.
  useEffect(() => {
    try {
      const transform = compileTransform(customSource);
      const probe = transform(() => new Map(), 0);
      probe(0);
      setCompileError(null);
    } catch (err) {
      setCompileError((err as Error).message);
    }
  }, [customSource]);

  // Recompute the *transformed* intervals so the piano roll reflects the
  // current source. Debounced so typing doesn't redo the whole pipeline on
  // every keystroke. On compile/runtime errors we leave the previous result
  // visible rather than blanking the roll.
  useEffect(() => {
    if (!bytes) {
      setTransformedIntervals([]);
      return;
    }
    if (compileError !== null) return;
    const handle = setTimeout(() => {
      try {
        const transform = compileTransform(customSource);
        const result = processMidiToEvents(bytes, transform, { trackIndex });
        setTransformedIntervals(eventsToIntervals(result.events));
      } catch {
        // Keep previous render visible.
      }
    }, 120);
    return () => clearTimeout(handle);
  }, [bytes, customSource, trackIndex, compileError]);

  const onFile = useCallback(async (file: File) => {
    setBusy(true);
    setOutput(null);
    setStatus(`reading ${file.name}…`);
    try {
      const buf = new Uint8Array(await file.arrayBuffer());
      const m = summarize(file, buf);
      setBytes(buf);
      setMeta(m);
      const firstWithNotes = m.noteCounts.findIndex((n) => n > 0);
      setTrackIndex(firstWithNotes >= 0 ? firstWithNotes : 0);
      setStatus(
        `loaded ${m.fileName} · ${m.byteLength.toLocaleString()} bytes`,
      );
    } catch (err) {
      setStatus(`failed to read file: ${(err as Error).message}`);
      setBytes(null);
      setMeta(null);
    } finally {
      setBusy(false);
    }
  }, []);

  const onPlayPause = useCallback(() => {
    if (!bytes || !meta) return;
    const player = playerRef.current ?? (playerRef.current = new MidiPlayer());
    if (player.isPlaying()) {
      player.stop();
      return;
    }
    // Dedupe rapid double-clicks: the second click arrives before the
    // deferred setTimeout has called player.play(), so player.isPlaying()
    // is still false. The ref lets us reject it synchronously.
    if (startingRef.current) return;
    startingRef.current = true;
    setPlaying(true);
    setProgress({ elapsed: 0, total: 0 });
    setStatus("rendering…");
    // Defer one tick so the button visibly flips before we do the work.
    setTimeout(async () => {
      try {
        const transform = compileTransform(customSource);
        const t0 = performance.now();
        const result = processMidiToEvents(bytes, transform, { trackIndex });
        const renderMs = performance.now() - t0;
        await player.play(
          result.events,
          result.ticksPerBeat,
          result.microsecondsPerBeat,
          {
            onProgress: (elapsed, total) => setProgress({ elapsed, total }),
            onEnded: () => {
              setPlaying(false);
              setStatus("playback ended");
            },
            onLoadingChange: (loading) => {
              setLoadingPiano(loading);
              if (loading) setStatus("loading piano soundfont…");
            },
          },
        );
        setStatus(`playing · rendered in ${renderMs.toFixed(0)} ms`);
      } catch (err) {
        setStatus(`error: ${(err as Error).message}`);
        setPlaying(false);
        setLoadingPiano(false);
      } finally {
        startingRef.current = false;
      }
    }, 0);
  }, [bytes, meta, customSource, trackIndex]);

  const onProcess = useCallback(() => {
    if (!bytes || !meta) return;
    setBusy(true);
    setStatus("rendering…");
    // Defer one tick so "rendering…" paints before we block the main thread.
    setTimeout(() => {
      try {
        const transform = compileTransform(customSource);
        const t0 = performance.now();
        const out = processMidi(bytes, transform, { trackIndex });
        const elapsed = performance.now() - t0;
        const baseName = meta.fileName.replace(/\.midi?$/i, "");
        // If the user edited the source away from the preset, the effect
        // name no longer describes what's in the file.
        const label =
          customSource === EFFECT_SOURCES[effect] ? effect : "custom";
        const outName = `${baseName}.${label}.mid`;
        downloadBytes(out, outName);
        setOutput({ name: outName, size: out.length, elapsedMs: elapsed });
        setStatus(
          `wrote ${outName} · ${out.length.toLocaleString()} bytes · ${elapsed.toFixed(0)} ms`,
        );
      } catch (err) {
        setStatus(`error: ${(err as Error).message}`);
      } finally {
        setBusy(false);
      }
    }, 0);
  }, [bytes, meta, trackIndex, effect, customSource]);

  // ---- derived ----

  const playbackPct = useMemo(() => {
    if (progress.total <= 0) return 0;
    return Math.min(100, (progress.elapsed / progress.total) * 100);
  }, [progress]);

  // Length of the *transformed* result in seconds. Falls back to the source
  // track's length if the pipeline hasn't produced any intervals yet (e.g.
  // file just loaded but the debounced effect hasn't fired).
  const totalSeconds = useMemo(() => {
    if (!meta) return null;
    const usingTransformed = transformedIntervals.length > 0;
    const ticks = usingTransformed
      ? transformedIntervals.reduce((m, iv) => Math.max(m, iv.end), 0)
      : (meta.trackEndTicks[trackIndex] ?? 0);
    return (ticks / meta.ticksPerBeat) * (meta.microsecondsPerBeat / 1_000_000);
  }, [meta, trackIndex, transformedIntervals]);

  const pitchSpan = useMemo(() => {
    if (transformedIntervals.length === 0) return "—";
    // Loop instead of spread — Math.min(...arr) blows the stack at ~125k args.
    let lo = 127;
    let hi = 0;
    for (const iv of transformedIntervals) {
      if (iv.note < lo) lo = iv.note;
      if (iv.note > hi) hi = iv.note;
    }
    return `${noteName(lo)} – ${noteName(hi)}`;
  }, [transformedIntervals]);

  // Ruler labels for the piano roll, in seconds, derived from the transformed
  // length so the timeline matches what's actually drawn.
  const rulerLabels = useMemo(() => {
    if (!meta || totalSeconds == null) {
      return ["0", "", "", "", "", "", "", "", ""];
    }
    return Array.from({ length: 9 }, (_, i) =>
      ((totalSeconds * i) / 8).toFixed(1),
    );
  }, [meta, totalSeconds]);

  // ---- handlers wrapping the file zone ----
  const openPicker = () => fileInputRef.current?.click();

  const handleDragOver = (e: React.DragEvent) => {
    e.preventDefault();
    setDragActive(true);
  };
  const handleDragLeave = () => setDragActive(false);
  const handleDrop = (e: React.DragEvent) => {
    e.preventDefault();
    setDragActive(false);
    const f = e.dataTransfer.files?.[0];
    if (f) void onFile(f);
  };

  const sourceLineCount = customSource.split("\n").length;

  return (
    <div
      className="min-h-screen w-full"
      style={{
        backgroundColor: "#ffffff",
        color: INK,
        fontFeatureSettings: '"ss01", "cv11"',
      }}
    >
      {/* ---------- masthead ---------- */}
      <header className="w-full" style={{ borderBottom: `1px solid ${HAIRLINE}` }}>
        <div className="max-w-[1180px] mx-auto px-12 h-11 flex items-center justify-between text-[11px]">
          <div className="flex items-center gap-8">
            <span className="font-medium tracking-tight">music-sequencing-dsl</span>
            <span style={{ color: MUTED }}>v0.1.0</span>
          </div>
          <div className="flex items-center gap-8" style={{ color: MUTED }}>
            <span>readme</span>
            <span>tests</span>
            <span>github</span>
            <span style={{ color: INK }}>/ client-only</span>
          </div>
        </div>
      </header>

      {/* ---------- hero ---------- */}
      <section
        className="max-w-[1180px] mx-auto px-12 pt-14 pb-10"
        style={{ borderBottom: `1px solid ${HAIRLINE}` }}
      >
        <div className="grid grid-cols-12 gap-8 items-end">
          <div className="col-span-2">
            <div
              className="text-[10px] tracking-[0.08em] uppercase font-mono"
              style={{ color: MUTED }}
            >
              000 — tool
            </div>
            <div className="text-[11px] mt-1" style={{ color: MUTED }}>
              2026
            </div>
          </div>
          <div className="col-span-7">
            <h1
              className="font-medium tracking-[-0.04em] leading-[0.92] whitespace-nowrap"
              style={{ fontSize: "68px" }}
            >
              midi, as a <span style={{ color: ACCENT }}>function</span>.
            </h1>
          </div>
          <div className="col-span-3">
            <p className="text-[12px] leading-[1.55]" style={{ color: MUTED }}>
              upload a .mid file, pick a transform, and remix it in your
              browser. compositions are functions of time. no server, no
              upload, nothing leaves this tab.
            </p>
          </div>
        </div>

        {/* stat row */}
        <div
          className="grid grid-cols-12 gap-8 mt-10 pt-4"
          style={{ borderTop: `1px solid ${HAIRLINE}` }}
        >
          {[
            ["input", ".mid, .midi"],
            ["transform", "typescript dsl"],
            ["runtime", "client-only"],
            ["output", ".mid"],
          ].map(([k, v]) => (
            <div key={k} className="col-span-3">
              <div
                className="text-[11px] tracking-[0.06em] uppercase mb-1.5 font-mono"
                style={{ color: MUTED }}
              >
                {k}
              </div>
              <div className="text-[14px]">{v}</div>
            </div>
          ))}
        </div>
      </section>

      {/* ---------- 01 source ---------- */}
      <section
        className="max-w-[1180px] mx-auto px-12 py-16"
        style={{ borderBottom: `1px solid ${HAIRLINE}` }}
      >
        <div className="grid grid-cols-12 gap-8">
          <div className="col-span-2">
            <div
              className="text-[10px] tracking-[0.08em] uppercase font-mono"
              style={{ color: MUTED }}
            >
              01
            </div>
            <div className="text-[13px] mt-1">source</div>
          </div>

          <div className="col-span-7">
            <button
              type="button"
              onClick={openPicker}
              onDragOver={handleDragOver}
              onDragLeave={handleDragLeave}
              onDrop={handleDrop}
              className="relative aspect-[3/1] w-full flex items-center justify-center cursor-pointer bg-white"
              style={{
                border: `1px solid ${HAIRLINE}`,
                outline: dragActive ? `1px dashed ${ACCENT_BRIGHT}` : "none",
                outlineOffset: "-6px",
              }}
            >
              <input
                ref={fileInputRef}
                type="file"
                accept=".mid,.midi,audio/midi"
                className="hidden"
                onChange={(e) => {
                  const f = e.target.files?.[0];
                  if (f) void onFile(f);
                }}
              />

              <div className="flex flex-col items-center gap-3 pointer-events-none">
                <svg width="28" height="28" viewBox="0 0 28 28" fill="none">
                  <line x1="14" y1="4" x2="14" y2="24" stroke={INK} strokeWidth="1" />
                  <line x1="4" y1="14" x2="24" y2="14" stroke={INK} strokeWidth="1" />
                </svg>
                <div className="text-[12px]">
                  {meta ? meta.fileName : "drop a .mid file here"}
                </div>
                <div className="text-[10px]" style={{ color: MUTED }}>
                  {meta ? "click to replace" : "or click to browse"}
                </div>
              </div>

              {/* corner ticks */}
              {(
                [
                  ["-top-px", "-left-px", "borderLeft", "borderTop"],
                  ["-top-px", "-right-px", "borderRight", "borderTop"],
                  ["-bottom-px", "-left-px", "borderLeft", "borderBottom"],
                  ["-bottom-px", "-right-px", "borderRight", "borderBottom"],
                ] as const
              ).map(([v, h, b1, b2], i) => (
                <div
                  key={i}
                  className={`absolute ${v} ${h} w-3 h-3 pointer-events-none`}
                  style={{
                    [b1]: `1.5px solid ${ACCENT_BRIGHT}`,
                    [b2]: `1.5px solid ${ACCENT_BRIGHT}`,
                  }}
                />
              ))}
            </button>
          </div>

          <div className="col-span-3">
            <div
              className="text-[10px] tracking-[0.06em] uppercase mb-2 font-mono"
              style={{ color: MUTED }}
            >
              loaded
            </div>
            <div className="text-[13px]">
              {meta?.fileName ?? <span style={{ color: MUTED }}>—</span>}
            </div>
            <div className="mt-4 space-y-1.5 text-[11px]" style={{ color: MUTED }}>
              <Stat
                k="size"
                v={
                  meta
                    ? `${(meta.byteLength / 1024).toFixed(1)} kb`
                    : "—"
                }
              />
              <Stat k="tracks" v={meta?.numTracks?.toString() ?? "—"} />
              <Stat
                k="notes"
                v={
                  meta
                    ? meta.noteCounts
                        .reduce((a, b) => a + b, 0)
                        .toLocaleString()
                    : "—"
                }
              />
              <Stat
                k="tempo"
                v={meta ? formatBpm(meta.microsecondsPerBeat) : "—"}
              />
              <Stat
                k="length"
                v={totalSeconds != null ? formatDuration(totalSeconds) : "—"}
              />
            </div>
          </div>
        </div>
      </section>

      {/* ---------- 02 transform ---------- */}
      <section
        className="max-w-[1180px] mx-auto px-12 py-16"
        style={{ borderBottom: `1px solid ${HAIRLINE}` }}
      >
        <div className="grid grid-cols-12 gap-8">
          <div className="col-span-2">
            <div
              className="text-[10px] tracking-[0.08em] uppercase font-mono"
              style={{ color: MUTED }}
            >
              02
            </div>
            <div className="text-[13px] mt-1">transform</div>
            <div
              className="mt-4 text-[11px] leading-[1.55]"
              style={{ color: MUTED }}
            >
              compositions are functions of time. each transform wraps the
              source and returns a new function.
            </div>
          </div>

          <div className="col-span-7" style={{ border: `1px solid ${HAIRLINE}` }}>
            {/* editor top bar */}
            <div
              className="flex items-center justify-between px-4 h-8 text-[10px] font-mono"
              style={{ borderBottom: `1px solid ${HAIRLINE}`, color: MUTED }}
            >
              <span>remix.ts</span>
              <span>
                ts · {sourceLineCount} line{sourceLineCount === 1 ? "" : "s"}
              </span>
            </div>

            {/* editable, syntax-highlighted source */}
            <CodeEditor value={customSource} onChange={setCustomSource} />

            {/* editor bottom bar — compile status */}
            <div
              className="flex items-center justify-between px-4 h-9 text-[10px] font-mono"
              style={{
                borderTop: `1px solid ${HAIRLINE}`,
                color: compileError ? "#c0392b" : MUTED,
              }}
            >
              <span>{compileError ? "✗ compile error" : "● ok"}</span>
              <span
                className="truncate pl-4"
                style={{ maxWidth: "70%" }}
                title={compileError ?? ""}
              >
                {compileError ?? "(base, endTime) ⇒ (t) ⇒ midiSound"}
              </span>
            </div>
          </div>

          <div className="col-span-3">
            <div
              className="text-[10px] tracking-[0.06em] uppercase mb-2 font-mono"
              style={{ color: MUTED }}
            >
              transforms
            </div>
            <div
              className="space-y-1.5 text-[11px] font-mono"
            >
              {(Object.keys(EFFECT_LABELS) as EffectName[]).map((name) => {
                const active = name === effect;
                return (
                  <button
                    key={name}
                    type="button"
                    onClick={() => {
                      setEffect(name);
                      setCustomSource(EFFECT_SOURCES[name]);
                    }}
                    className="w-full flex justify-between gap-2 text-left"
                    style={{
                      borderBottom: "1px dotted #e5e5e5",
                      paddingBottom: "4px",
                      cursor: "pointer",
                    }}
                  >
                    <span
                      style={{
                        color: active ? ACCENT_BRIGHT : ACCENT,
                        fontWeight: active ? 600 : 400,
                      }}
                    >
                      {EFFECT_LABELS[name]}
                      {active ? " ●" : ""}
                    </span>
                    <span style={{ color: MUTED }}>
                      {EFFECT_DESCRIPTIONS[name]}
                    </span>
                  </button>
                );
              })}
            </div>

            {meta && meta.numTracks > 1 && (
              <>
                <div
                  className="text-[10px] tracking-[0.06em] uppercase mt-6 mb-2 font-mono"
                  style={{ color: MUTED }}
                >
                  track
                </div>
                <select
                  value={trackIndex}
                  onChange={(e) => setTrackIndex(Number(e.target.value))}
                  className="w-full text-[11px] font-mono bg-white"
                  style={{
                    border: `1px solid ${HAIRLINE}`,
                    padding: "4px 6px",
                    color: INK,
                  }}
                >
                  {meta.noteCounts.map((count, i) => (
                    <option key={i} value={i}>
                      track {i} — {count} notes
                    </option>
                  ))}
                </select>
              </>
            )}
          </div>
        </div>
      </section>

      {/* ---------- 03 preview ---------- */}
      <section
        className="max-w-[1180px] mx-auto px-12 py-16"
        style={{ borderBottom: `1px solid ${HAIRLINE}` }}
      >
        <div className="grid grid-cols-12 gap-8">
          <div className="col-span-2">
            <div
              className="text-[10px] tracking-[0.08em] uppercase font-mono"
              style={{ color: MUTED }}
            >
              03
            </div>
            <div className="text-[13px] mt-1">preview</div>
            <div
              className="mt-4 text-[11px] leading-[1.55]"
              style={{ color: MUTED }}
            >
              piano roll of the transformed track. updates as you edit.
            </div>
          </div>

          <div className="col-span-10" style={{ border: `1px solid ${HAIRLINE}` }}>
            {/* ruler */}
            <div
              className="h-6 flex items-center px-3 text-[9px] justify-between font-mono"
              style={{ borderBottom: `1px solid ${HAIRLINE}`, color: MUTED }}
            >
              {rulerLabels.map((t, i) => (
                <span key={i}>{t}</span>
              ))}
            </div>

            {/* roll */}
            <div className="relative h-[220px] bg-white overflow-hidden">
              {transformedIntervals.length > 0 ? (
                <PianoRoll intervals={transformedIntervals} />
              ) : (
                <div
                  className="absolute inset-0 flex items-center justify-center text-[11px] font-mono"
                  style={{ color: MUTED }}
                >
                  load a .mid file to preview
                </div>
              )}
            </div>

            {/* bottom info bar */}
            <div
              className="h-7 flex items-center justify-between px-3 text-[10px] font-mono"
              style={{ borderTop: `1px solid ${HAIRLINE}`, color: MUTED }}
            >
              <div className="flex gap-5">
                <span>track {trackIndex.toString().padStart(2, "0")}</span>
                <span>{transformedIntervals.length} notes</span>
                <span>{pitchSpan}</span>
              </div>
              <div className="flex gap-5">
                <span>source</span>
                <span style={{ color: ACCENT }}>● transformed</span>
              </div>
            </div>
          </div>
        </div>
      </section>

      {/* ---------- 04 render & download ---------- */}
      <section
        className="max-w-[1180px] mx-auto px-12 py-16"
        style={{ borderBottom: `1px solid ${HAIRLINE}` }}
      >
        <div className="grid grid-cols-12 gap-8 items-center">
          <div className="col-span-2">
            <div
              className="text-[10px] tracking-[0.08em] uppercase font-mono"
              style={{ color: MUTED }}
            >
              04
            </div>
            <div className="text-[13px] mt-1">render</div>
          </div>

          <div className="col-span-7">
            <div className="flex items-center gap-6">
              <button
                type="button"
                onClick={onPlayPause}
                disabled={!bytes || (compileError !== null && !playing)}
                className="w-8 h-8 flex items-center justify-center shrink-0 bg-white relative"
                style={{
                  border: `1px solid ${INK}`,
                  cursor:
                    !bytes || (compileError !== null && !playing)
                      ? "not-allowed"
                      : "pointer",
                  opacity:
                    !bytes || (compileError !== null && !playing) ? 0.4 : 1,
                }}
                aria-label={playing ? "stop" : "play"}
                title={loadingPiano ? "loading piano…" : playing ? "stop" : "play"}
              >
                {loadingPiano ? (
                  // Pulsing dot while the soundfont downloads.
                  <span
                    className="block w-1.5 h-1.5 rounded-full"
                    style={{
                      backgroundColor: ACCENT_BRIGHT,
                      boxShadow: `0 0 6px ${ACCENT_BRIGHT}`,
                      animation: "msd-pulse 0.9s ease-in-out infinite",
                    }}
                  />
                ) : playing ? (
                  <svg width="9" height="9" viewBox="0 0 9 9">
                    <rect x="1" y="1" width="7" height="7" fill={INK} />
                  </svg>
                ) : (
                  <svg width="9" height="9" viewBox="0 0 9 9">
                    <path d="M1 0.5 L8 4.5 L1 8.5 Z" fill={INK} />
                  </svg>
                )}
              </button>

              <div className="flex-1">
                <div className="flex items-baseline justify-between mb-2 text-[10px] font-mono">
                  <span>{formatClock(progress.elapsed)}</span>
                  <span style={{ color: MUTED }}>
                    {meta
                      ? `${meta.fileName.replace(/\.midi?$/i, "")} · ${effect}`
                      : "no file"}
                  </span>
                  <span>
                    {progress.total > 0
                      ? formatClock(progress.total)
                      : totalSeconds != null
                        ? formatClock(totalSeconds)
                        : "—:—"}
                  </span>
                </div>
                <div
                  className="relative h-px w-full"
                  style={{ backgroundColor: INK }}
                >
                  <div
                    className="absolute top-0 left-0 h-px"
                    style={{
                      width: `${playbackPct}%`,
                      backgroundColor: ACCENT_BRIGHT,
                      boxShadow: `0 0 6px ${ACCENT_GLOW}`,
                    }}
                  />
                  {playing && progress.total > 0 && (
                    <div
                      className="absolute w-px h-3 -translate-y-1/2 top-1/2"
                      style={{
                        left: `${playbackPct}%`,
                        backgroundColor: ACCENT_BRIGHT,
                        boxShadow: `0 0 6px ${ACCENT_BRIGHT}`,
                      }}
                    />
                  )}
                </div>
              </div>
            </div>
          </div>

          <div className="col-span-3 flex items-center justify-end gap-4">
            <button
              type="button"
              onClick={onProcess}
              disabled={busy || !bytes || compileError !== null}
              className="px-4 h-8 flex items-center text-[11px] bg-white"
              style={{
                border: `1px solid ${INK}`,
                cursor:
                  busy || !bytes || compileError !== null
                    ? "not-allowed"
                    : "pointer",
                opacity:
                  busy || !bytes || compileError !== null ? 0.4 : 1,
              }}
            >
              {busy ? "rendering…" : "download .mid"}
            </button>
          </div>
        </div>

        {/* status line */}
        <div
          className="mt-6 text-[10px] font-mono"
          style={{ color: MUTED }}
        >
          {status}
        </div>
      </section>

      {/* ---------- footer ---------- */}
      <footer
        className="max-w-[1180px] mx-auto px-12 py-6 flex items-center justify-between text-[10px] font-mono"
        style={{ color: MUTED }}
      >
        <span>music-sequencing-dsl © 2026</span>
        <span>composition = (t) ⇒ midiSound</span>
        <span>built on ts, no backend</span>
      </footer>
    </div>
  );
}

function Stat({ k, v }: { k: string; v: string }) {
  return (
    <div className="flex justify-between">
      <span>{k}</span>
      <span style={{ color: INK }}>{v}</span>
    </div>
  );
}

