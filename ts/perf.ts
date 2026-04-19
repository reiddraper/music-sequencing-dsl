// Synthetic perf harness for the DSL.
// Builds MIDI files with N notes over D ticks, then benches four lookup
// strategies (linear, sortedScan, bucketed, segmentTree) against each other,
// plus the end-to-end pipeline using the production (linear) strategy.
import { parseMidi, writeMidi, type MidiData, type MidiEvent } from "midi-file";
import {
  echos,
  extractNoteIntervals,
  flicker,
  midiToComposition,
  processMidi,
  reversedComposition,
  sample,
  samplesToEvents,
  trackAbsoluteTime,
  type Composition,
  type MidiSound,
  type NoteInterval,
} from "./core";
import {
  bucketed,
  linear,
  segmentTree,
  sortedScan,
  type LookupBuilder,
} from "./lookups";

function buildSyntheticMidi(opts: {
  numNotes: number;
  totalTicks: number;
  noteLenTicks: number;
  ticksPerBeat?: number;
}): Uint8Array {
  const { numNotes, totalTicks, noteLenTicks } = opts;
  const ticksPerBeat = opts.ticksPerBeat ?? 480;

  type Abs = { time: number; event: MidiEvent };
  const abs: Abs[] = [];
  for (let i = 0; i < numNotes; i++) {
    const start = Math.floor((i / numNotes) * (totalTicks - noteLenTicks));
    const end = start + noteLenTicks;
    const note = 36 + (i % 60);
    const channel = i % 4;
    abs.push({
      time: start,
      event: {
        deltaTime: 0,
        type: "noteOn",
        channel,
        noteNumber: note,
        velocity: 80,
      },
    });
    abs.push({
      time: end,
      event: {
        deltaTime: 0,
        type: "noteOff",
        channel,
        noteNumber: note,
        velocity: 0,
      },
    });
  }
  abs.sort((a, b) => a.time - b.time);

  const noteTrack: MidiEvent[] = [];
  let prev = 0;
  for (const { time, event } of abs) {
    noteTrack.push({ ...event, deltaTime: time - prev });
    prev = time;
  }
  noteTrack.push({ deltaTime: 0, type: "endOfTrack", meta: true });

  const midi: MidiData = {
    header: { format: 1, numTracks: 2, ticksPerBeat },
    tracks: [
      [{ deltaTime: 0, type: "endOfTrack", meta: true }],
      noteTrack,
    ],
  };
  return Uint8Array.from(writeMidi(midi));
}

function timeMs(label: string, fn: () => void): number {
  // Warm up once so we're not measuring first-call JIT noise.
  fn();
  const start = performance.now();
  fn();
  const ms = performance.now() - start;
  console.log(`  ${label.padEnd(32)} ${ms.toFixed(2).padStart(9)} ms`);
  return ms;
}

function soundsEqual(a: MidiSound, b: MidiSound): boolean {
  if (a.size !== b.size) return false;
  for (const [k, v] of a) if (b.get(k) !== v) return false;
  return true;
}

// Sanity check: the four strategies must agree on every sample, otherwise
// the perf numbers are meaningless. Throws on mismatch.
function verifyAgreement(intervals: NoteInterval[], endTime: number) {
  const builders: Array<[string, LookupBuilder]> = [
    ["linear", linear],
    ["sortedScan", sortedScan],
    ["bucketed", bucketed],
    ["segmentTree", segmentTree],
  ];
  const lookups = builders.map(([n, b]) => [n, b(intervals)] as const);
  // Sample a sparse set of probe points (not every tick — would dominate runtime).
  const probes: number[] = [];
  for (let t = 0; t < endTime; t += Math.max(1, Math.floor(endTime / 200))) {
    probes.push(t);
  }
  const reference = lookups[0][1];
  for (const t of probes) {
    const expected = reference(t);
    for (let i = 1; i < lookups.length; i++) {
      const [name, lk] = lookups[i];
      const got = lk(t);
      if (!soundsEqual(expected, got)) {
        throw new Error(
          `${name} disagrees with linear at t=${t}: ` +
            `expected size=${expected.size}, got size=${got.size}`,
        );
      }
    }
  }
}

function runScenario(numNotes: number, totalTicks: number) {
  const noteLenTicks = 240;
  const bytes = buildSyntheticMidi({ numNotes, totalTicks, noteLenTicks });
  const sizeKb = (bytes.length / 1024).toFixed(1);
  console.log(
    `\n=== ${numNotes} notes over ${totalTicks} ticks (${sizeKb} KB on disk) ===`,
  );

  const midi = parseMidi(bytes);
  const trackAbsolute = trackAbsoluteTime(midi.tracks[1]);
  const intervals = extractNoteIntervals(trackAbsolute);
  const endTime = trackAbsolute.reduce((m, e) => Math.max(m, e.time), 0);

  verifyAgreement(intervals, endTime);

  console.log(
    `  endTime=${endTime}, samples=${endTime}, ` +
      `naive work = ${(endTime * numNotes).toLocaleString()}`,
  );

  // --- Inner-loop: build lookup once, query at every integer tick. ---
  console.log("  inner query loop (build + query × samples):");
  const builders: Array<[string, LookupBuilder]> = [
    ["linear", linear],
    ["sortedScan", sortedScan],
    ["bucketed", bucketed],
    ["segmentTree", segmentTree],
  ];
  for (const [name, build] of builders) {
    timeMs(name, () => {
      const lookup = build(intervals);
      for (let t = 0; t < endTime; t++) lookup(t);
    });
  }

  // --- End-to-end pipeline. We bench each lookup strategy as the default,
  //     so the user can see how the choice ripples through the whole pipeline
  //     (not just the inner query loop). ---
  console.log("  end-to-end (parse → compose → sample → diff → write):");
  const effects: Array<[string, (b: Composition, e: number) => Composition]> = [
    ["identity", (b) => b],
    ["flicker", (b) => flicker(b)],
    ["reversed", (b, e) => reversedComposition(b, e)],
    ["echos", (b) => echos(b)],
  ];
  for (const [strategyName, build] of builders) {
    for (const [effectName, transform] of effects) {
      timeMs(`${strategyName} / ${effectName}`, () => {
        processMidi(bytes, transform, { lookup: build });
      });
    }
  }

  // Silence unused-import warnings if a builder gets removed during tweaking.
  void midiToComposition;
  void sample;
  void samplesToEvents;
}

function main() {
  console.log("music-sequencing-dsl perf harness");
  console.log(`node ${process.version}`);

  const scenarios: Array<[number, number]> = [
    [50, 5_000],
    [200, 15_000],
    [500, 30_000],
    [1000, 60_000],
    [2000, 120_000],
  ];
  for (const [n, ticks] of scenarios) runScenario(n, ticks);
}

main();
