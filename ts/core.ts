// Pure, environment-agnostic music-sequencing DSL.
// No Node or DOM imports — runs unchanged in browsers and Node.

import {
  parseMidi,
  writeMidi,
  type MidiData,
  type MidiEvent,
} from "midi-file";
import { diff, toOld, toNew } from "./delta";
// Lookup strategies are defined in lookups.ts. The import is fine even though
// lookups.ts pulls types from this file — values from lookups.ts (`bucketed`)
// are only touched at call time, not at module-eval time, so ESM handles the
// cycle correctly.
import { bucketed, type LookupBuilder } from "./lookups";

// MidiSound: which (channel, note) pairs are sounding, with their velocities.
// Key encoding: channel * 256 + note (channel and note are 0..127).
export type Key = number;
export type MidiSound = Map<Key, number>;

export const keyOf = (channel: number, note: number): Key =>
  channel * 256 + note;
export const channelOf = (k: Key): number => Math.floor(k / 256);
export const noteOf = (k: Key): number => k % 256;

export type Composition = (t: number) => MidiSound;

export type AbsEvent = { time: number; event: MidiEvent };

export function trackAbsoluteTime(track: MidiEvent[]): AbsEvent[] {
  let t = 0;
  const out: AbsEvent[] = [];
  for (const e of track) {
    t += e.deltaTime;
    out.push({ time: t, event: e });
  }
  return out;
}

export type NoteInterval = {
  start: number;
  end: number;
  channel: number;
  note: number;
  velocity: number;
};

export function extractNoteIntervals(track: AbsEvent[]): NoteInterval[] {
  const open = new Map<Key, { start: number; velocity: number }>();
  const out: NoteInterval[] = [];
  for (const { time, event } of track) {
    if (event.type === "noteOn" && event.velocity > 0) {
      open.set(keyOf(event.channel, event.noteNumber), {
        start: time,
        velocity: event.velocity,
      });
    } else if (
      event.type === "noteOff" ||
      (event.type === "noteOn" && event.velocity === 0)
    ) {
      const k = keyOf(event.channel, event.noteNumber);
      const started = open.get(k);
      if (started) {
        out.push({
          start: started.start,
          end: time,
          channel: event.channel,
          note: event.noteNumber,
          velocity: started.velocity,
        });
        open.delete(k);
      }
    }
  }
  return out;
}

// Composition that returns the set of notes whose [start,end] interval contains t.
// Defaults to the bucketed lookup strategy; pass an alternative LookupBuilder
// (e.g. `linear` from ./lookups.js) to use a different one — useful in tests.
export function midiToComposition(
  track: AbsEvent[],
  buildLookup: LookupBuilder = bucketed,
): Composition {
  return buildLookup(extractNoteIntervals(track));
}

export function sample(
  rate: number,
  end: number,
  composition: Composition,
): Array<{ t: number; sound: MidiSound }> {
  const out: Array<{ t: number; sound: MidiSound }> = [];
  let t = 0;
  // Sample through the stated end (inclusive) so notes sounding at the
  // final tick get their closing transition captured.
  for (; t <= end + 1e-9; t += rate) {
    out.push({ t, sound: composition(t) });
  }
  // Continue sampling while the composition still produces sound, so
  // trailing content added by transforms (e.g. `echos`) isn't truncated.
  // We push the first empty sample so held notes get their noteOff. The
  // tail is capped at 2× end as a safety net against periodic transforms
  // that never fall silent.
  const tailCap = Math.max(end * 2, end + rate);
  for (; t <= tailCap + 1e-9; t += rate) {
    const sound = composition(t);
    out.push({ t, sound });
    if (sound.size === 0) break;
  }
  // If we hit the cap with notes still sounding, append an empty sample so
  // every held note gets a closing transition in the diff.
  if (out.length > 0 && out[out.length - 1].sound.size > 0) {
    out.push({ t, sound: new Map() });
  }
  return out;
}

export type NoteEventKind = "on" | "off";
export type SequencedEvent = {
  t: number;
  channel: number;
  note: number;
  velocity: number;
  kind: NoteEventKind;
};

export function samplesToEvents(
  samples: Array<{ t: number; sound: MidiSound }>,
): SequencedEvent[] {
  const events: SequencedEvent[] = [];
  let prev: MidiSound = new Map();
  for (const { t, sound } of samples) {
    const d = diff(prev, sound);
    for (const [k, v] of toOld(d)) {
      events.push({
        t,
        channel: channelOf(k),
        note: noteOf(k),
        velocity: v,
        kind: "off",
      });
    }
    // toNew() already yields Delta entries at their new velocity, so we
    // don't iterate toDelta() separately — doing so would emit a duplicate
    // noteOn at the same tick.
    for (const [k, v] of toNew(d)) {
      events.push({
        t,
        channel: channelOf(k),
        note: noteOf(k),
        velocity: v,
        kind: "on",
      });
    }
    prev = sound;
  }
  return events;
}

// --- Composition combinators ---

export function rationalRemainder(x: number, y: number): number {
  return x - Math.floor(x / y) * y;
}

export function loopAt(duration: number, c: Composition): Composition {
  return (t) => c(rationalRemainder(t, duration));
}

export function mappendSounds(a: MidiSound, b: MidiSound): MidiSound {
  // Left-biased union, matching Haskell `Map`'s Semigroup.
  const out = new Map(b);
  for (const [k, v] of a) out.set(k, v);
  return out;
}

export function mapVelocities(
  s: MidiSound,
  f: (v: number) => number,
): MidiSound {
  const out: MidiSound = new Map();
  for (const [k, v] of s) out.set(k, f(v));
  return out;
}

export function reversedComposition(
  c: Composition,
  endTime: number,
): Composition {
  return (t) => c(endTime - t);
}

export function echos(c: Composition, delay: number = 960): Composition {
  return (t) =>
    mappendSounds(
      c(t),
      mapVelocities(c(t - delay), (v) => Math.floor(v / 3)),
    );
}

export function flange(c: Composition): Composition {
  return (t) => {
    const d = Math.sin(t / 240) * 120;
    return c(t + d);
  };
}

export function flicker(c: Composition): Composition {
  return (t) => {
    const ticker = Math.floor(t / 120);
    return ticker % 2 === 0 ? c(t) : new Map();
  };
}

// --- Bytes ↔ MidiData ↔ rendered output ---

export function parseMidiBytes(bytes: ArrayLike<number>): MidiData {
  return parseMidi(bytes);
}

export function writeMidiBytes(midi: MidiData): Uint8Array {
  return Uint8Array.from(writeMidi(midi));
}

// Render a sequence of absolute-time events to a single-track MidiData.
export function eventsToMidi(
  events: SequencedEvent[],
  opts: { ticksPerBeat?: number; programNumber?: number } = {},
): MidiData {
  const ticksPerBeat = opts.ticksPerBeat ?? 480;
  const programNumber = opts.programNumber ?? 1;
  const midiTrack: MidiEvent[] = [
    {
      deltaTime: 0,
      type: "programChange",
      channel: 0,
      programNumber,
    },
  ];
  let lastTime = 0;
  for (const e of events) {
    const tInt = Math.floor(e.t);
    const delta = tInt - lastTime;
    lastTime = tInt;
    if (e.kind === "on") {
      midiTrack.push({
        deltaTime: delta,
        type: "noteOn",
        channel: e.channel,
        noteNumber: e.note,
        velocity: e.velocity,
      });
    } else {
      midiTrack.push({
        deltaTime: delta,
        type: "noteOff",
        channel: e.channel,
        noteNumber: e.note,
        velocity: e.velocity,
      });
    }
  }
  midiTrack.push({ deltaTime: 0, type: "endOfTrack", meta: true });
  return {
    header: { format: 1, numTracks: 1, ticksPerBeat },
    tracks: [midiTrack],
  };
}

// Pair an absolute-time stream of noteOn/noteOff events into [start, end]
// intervals per (channel, note). A new noteOn while the same key is held
// closes the prior interval at the new on-time. Anything still held at the
// end of the stream is closed at the last observed tick.
//
// This is the inverse of `samplesToEvents` for display/scheduling purposes —
// it lets the piano roll and the audio player share a single representation.
export function eventsToIntervals(
  events: SequencedEvent[],
): NoteInterval[] {
  type Held = {
    start: number;
    velocity: number;
    channel: number;
    note: number;
  };
  const held = new Map<number, Held>();
  const out: NoteInterval[] = [];
  let lastTick = 0;
  for (const e of events) {
    if (e.t > lastTick) lastTick = e.t;
    const k = (e.channel << 8) | e.note;
    if (e.kind === "on") {
      const prior = held.get(k);
      if (prior) {
        out.push({
          start: prior.start,
          end: e.t,
          channel: prior.channel,
          note: prior.note,
          velocity: prior.velocity,
        });
      }
      held.set(k, {
        start: e.t,
        velocity: e.velocity,
        channel: e.channel,
        note: e.note,
      });
    } else {
      const prior = held.get(k);
      if (prior) {
        out.push({
          start: prior.start,
          end: e.t,
          channel: prior.channel,
          note: prior.note,
          velocity: prior.velocity,
        });
        held.delete(k);
      }
    }
  }
  for (const prior of held.values()) {
    out.push({
      start: prior.start,
      end: lastTick,
      channel: prior.channel,
      note: prior.note,
      velocity: prior.velocity,
    });
  }
  return out;
}

// Result of running the full DSL pipeline on a MIDI file: the absolute-time
// note events, plus the timing info needed to schedule them in real time.
export type ProcessedMidi = {
  events: SequencedEvent[];
  ticksPerBeat: number;
  microsecondsPerBeat: number;
};

// Run parse → compose → sample → diff and return the sequenced events.
// `processMidi` (the byte writer below) is now a thin wrapper around this.
export function processMidiToEvents(
  inputBytes: ArrayLike<number>,
  transform: (base: Composition, endTime: number) => Composition,
  opts: { trackIndex?: number; rate?: number; lookup?: LookupBuilder } = {},
): ProcessedMidi {
  const rate = opts.rate ?? 1;
  const midi = parseMidiBytes(inputBytes);
  // Format-0 MIDI has a single track; default to 1 for multi-track files
  // (track 0 is usually the conductor) and fall back to the last available
  // track if the caller asked for one that doesn't exist.
  const defaultTrack = midi.tracks.length > 1 ? 1 : 0;
  const trackIndex = Math.min(
    opts.trackIndex ?? defaultTrack,
    midi.tracks.length - 1,
  );

  // First setTempo event in any track wins. Default 120 BPM if absent.
  let microsecondsPerBeat = 500_000;
  outer: for (const track of midi.tracks) {
    for (const e of track) {
      if (e.type === "setTempo") {
        microsecondsPerBeat = e.microsecondsPerBeat;
        break outer;
      }
    }
  }

  const track = midi.tracks[trackIndex];
  const trackAbsolute = trackAbsoluteTime(track);
  const base = midiToComposition(trackAbsolute, opts.lookup);
  const endTime = trackAbsolute.reduce((m, e) => Math.max(m, e.time), 0);
  const composition = transform(base, endTime);
  const samples = sample(rate, endTime, composition);
  const events = samplesToEvents(samples);

  return {
    events,
    ticksPerBeat: midi.header.ticksPerBeat ?? 480,
    microsecondsPerBeat,
  };
}

// One-shot: take input MIDI bytes and a composition transformer, return output bytes.
export function processMidi(
  inputBytes: ArrayLike<number>,
  transform: (base: Composition, endTime: number) => Composition,
  opts: { trackIndex?: number; rate?: number; lookup?: LookupBuilder } = {},
): Uint8Array {
  const { events, ticksPerBeat } = processMidiToEvents(
    inputBytes,
    transform,
    opts,
  );
  return writeMidiBytes(eventsToMidi(events, { ticksPerBeat }));
}
