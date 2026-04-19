// Property-based tests using fast-check + node:test.
//
// Three groups:
//   1. Lookup strategies — all four agree, and each interval is sounding
//      at its boundaries.
//   2. Delta — diff(m, m) is all Same; toOld/toNew round-trip the inputs.
//   3. samplesToEvents — replaying the events reconstructs each sample.
import test from "node:test";
import assert from "node:assert/strict";
import fc from "fast-check";

import {
  channelOf,
  eventsToIntervals,
  eventsToMidi,
  extractNoteIntervals,
  flicker,
  keyOf,
  loopAt,
  mapVelocities,
  mappendSounds,
  noteOf,
  parseMidiBytes,
  processMidiToEvents,
  rationalRemainder,
  reversedComposition,
  sample,
  samplesToEvents,
  trackAbsoluteTime,
  writeMidiBytes,
  type Composition,
  type Key,
  type MidiSound,
  type NoteInterval,
} from "./core";
import { bucketed, linear, segmentTree, sortedScan } from "./lookups";
import { diff, toDelta, toNew, toOld } from "./delta";
import type { MidiEvent } from "midi-file";

// ---------- helpers ----------

function soundsEqual(a: MidiSound, b: MidiSound): boolean {
  if (a.size !== b.size) return false;
  for (const [k, v] of a) if (b.get(k) !== v) return false;
  return true;
}

function fmtSound(s: MidiSound): string {
  const parts: string[] = [];
  for (const [k, v] of s) parts.push(`${channelOf(k)}/${noteOf(k)}=${v}`);
  return `{${parts.join(",")}}`;
}

// Generate intervals with unique (channel, note) per interval. We give the i-th
// interval a deterministic key derived from its index, which makes the result
// of every lookup strategy fully order-independent (no "which velocity wins"
// ambiguity when two intervals share a key and overlap).
const arbInterval = fc.record({
  start: fc.integer({ min: 0, max: 5_000 }),
  duration: fc.integer({ min: 0, max: 800 }),
  velocity: fc.integer({ min: 1, max: 127 }),
});
const arbIntervals = fc
  .array(arbInterval, { minLength: 0, maxLength: 150 })
  .map((raws) =>
    raws.map(
      (r, i): NoteInterval => ({
        start: r.start,
        end: r.start + r.duration,
        channel: i & 0xf,
        note: (i >> 4) & 0x7f,
        velocity: r.velocity,
      }),
    ),
  );

// A modest spread of probe times: includes negatives, zero, and well past the
// last note so we exercise out-of-range queries on every strategy.
const arbProbe = fc.integer({ min: -200, max: 6_500 });

// ---------- 1. Lookup strategies ----------

test("all four lookup strategies agree on every probe", () => {
  fc.assert(
    fc.property(
      arbIntervals,
      fc.array(arbProbe, { minLength: 1, maxLength: 40 }),
      (intervals, probes) => {
        const lin = linear(intervals);
        const ss = sortedScan(intervals);
        const bk = bucketed(intervals);
        const st = segmentTree(intervals);
        for (const t of probes) {
          const a = lin(t);
          const b = ss(t);
          const c = bk(t);
          const d = st(t);
          if (
            !soundsEqual(a, b) ||
            !soundsEqual(a, c) ||
            !soundsEqual(a, d)
          ) {
            // Build a useful failure message — fast-check will shrink and
            // print this on the minimal counterexample.
            assert.fail(
              `disagreement at t=${t}: ` +
                `linear=${fmtSound(a)}, sortedScan=${fmtSound(b)}, ` +
                `bucketed=${fmtSound(c)}, segmentTree=${fmtSound(d)}`,
            );
          }
        }
      },
    ),
  );
});

test("each interval is sounding at start, end, and midpoint", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      // Use bucketed since it's the production default.
      const lookup = bucketed(intervals);
      for (const iv of intervals) {
        const k = keyOf(iv.channel, iv.note);
        const mid = Math.floor((iv.start + iv.end) / 2);
        for (const t of [iv.start, iv.end, mid]) {
          const got = lookup(t).get(k);
          assert.equal(
            got,
            iv.velocity,
            `interval ${iv.channel}/${iv.note}=${iv.velocity} ` +
              `[${iv.start},${iv.end}] missing at t=${t} (got ${got})`,
          );
        }
      }
    }),
  );
});

test("a tick strictly outside all intervals returns an empty sound", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      // Pick a tick we know is past every interval's end.
      const maxEnd = intervals.reduce((m, i) => Math.max(m, i.end), -1);
      const t = maxEnd + 1;
      const lookup = bucketed(intervals);
      assert.equal(lookup(t).size, 0);
    }),
  );
});

// ---------- 2. Delta ----------

const arbMap = fc
  .array(
    fc.tuple(fc.integer({ min: 0, max: 50 }), fc.integer({ min: 0, max: 127 })),
    { maxLength: 30 },
  )
  .map((entries) => new Map(entries));

test("diff(m, m) emits no Old/New/Delta entries", () => {
  fc.assert(
    fc.property(arbMap, (m) => {
      const d = diff(m, m);
      assert.equal(toOld(d).size, 0);
      assert.equal(toNew(d).size, 0);
      assert.equal(toDelta(d).size, 0);
    }),
  );
});

test("toOld(diff(m1,m2)) keys are exactly m1 \\ m2 ∪ changed", () => {
  fc.assert(
    fc.property(arbMap, arbMap, (m1, m2) => {
      const d = diff(m1, m2);
      const old = toOld(d);
      // Every key in `old` is in m1.
      for (const k of old.keys()) assert.ok(m1.has(k));
      // Every key in m1 that's either absent from m2 or has a different value
      // is present in `old`.
      for (const [k, v1] of m1) {
        if (!m2.has(k) || m2.get(k) !== v1) {
          assert.ok(old.has(k), `expected ${k} in toOld`);
          assert.equal(old.get(k), v1);
        }
      }
    }),
  );
});

test("toNew(diff(m1,m2)) keys are exactly m2 \\ m1 ∪ changed", () => {
  fc.assert(
    fc.property(arbMap, arbMap, (m1, m2) => {
      const d = diff(m1, m2);
      const fresh = toNew(d);
      for (const k of fresh.keys()) assert.ok(m2.has(k));
      for (const [k, v2] of m2) {
        if (!m1.has(k) || m1.get(k) !== v2) {
          assert.ok(fresh.has(k));
          assert.equal(fresh.get(k), v2);
        }
      }
    }),
  );
});

// ---------- 3. samplesToEvents reconstruction ----------

test("replaying samplesToEvents events reconstructs each sample's sound", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      const lookup = bucketed(intervals);
      const endTime =
        intervals.reduce((m, i) => Math.max(m, i.end), 0) + 1;
      const samples = sample(1, endTime, lookup);
      const events = samplesToEvents(samples);

      // Walk samples in order; before checking each one, apply all events
      // whose absolute time equals the sample's time.
      const current = new Map<Key, number>();
      let evIdx = 0;
      for (const { t, sound } of samples) {
        while (evIdx < events.length && events[evIdx].t === t) {
          const e = events[evIdx++];
          const k = keyOf(e.channel, e.note);
          if (e.kind === "on") current.set(k, e.velocity);
          else current.delete(k);
        }
        if (!soundsEqual(current, sound)) {
          assert.fail(
            `at t=${t}: replay=${fmtSound(current)} != sample=${fmtSound(sound)}`,
          );
        }
      }
    }),
  );
});

// ---------- bonus: end-to-end via extractNoteIntervals + trackAbsoluteTime ----------

// ---------- 4. Regression properties for BUGS.md fixes ----------

// Bug 1: before the fix, a velocity change at time t produced two noteOn
// events (one from toNew(), one from toDelta()). Assert that no two events
// share the same (t, channel, note, kind) tuple.
test("samplesToEvents emits no duplicate events per (t, channel, note, kind)", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      const lookup = bucketed(intervals);
      const endTime =
        intervals.reduce((m, i) => Math.max(m, i.end), 0) + 1;
      const samples = sample(1, endTime, lookup);
      const events = samplesToEvents(samples);
      const seen = new Set<string>();
      for (const e of events) {
        const k = `${e.t}|${e.channel}|${e.note}|${e.kind}`;
        if (seen.has(k)) {
          assert.fail(
            `duplicate ${e.kind} at t=${e.t} ch=${e.channel} n=${e.note}`,
          );
        }
        seen.add(k);
      }
    }),
  );
});

// Sharpen the bug-1 property with a synthetic scenario that forces a
// velocity change: two overlapping intervals on the same (channel, note)
// where the second takes over with a different velocity. This is the
// precise case that the old code double-emitted.
test("overlapping same-key intervals with different velocity: one on per transition", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: 0, max: 100 }),
      fc.integer({ min: 1, max: 50 }),
      fc.integer({ min: 1, max: 50 }),
      fc.integer({ min: 1, max: 127 }),
      fc.integer({ min: 1, max: 127 }),
      (start, len1, gap, v1, v2) => {
        // Two intervals on (0, 60): [start, start+len1] and
        // [start+gap, start+len1+gap+10] — they overlap when gap < len1.
        fc.pre(v1 !== v2);
        const intervals: NoteInterval[] = [
          {
            start,
            end: start + len1,
            channel: 0,
            note: 60,
            velocity: v1,
          },
          {
            start: start + gap,
            end: start + len1 + gap + 10,
            channel: 0,
            note: 60,
            velocity: v2,
          },
        ];
        const lookup = linear(intervals);
        const endTime =
          intervals.reduce((m, i) => Math.max(m, i.end), 0) + 1;
        const events = samplesToEvents(sample(1, endTime, lookup));
        // For every tick, at most one noteOn and at most one noteOff on (0,60).
        const byTick = new Map<number, { on: number; off: number }>();
        for (const e of events) {
          const slot = byTick.get(e.t) ?? { on: 0, off: 0 };
          if (e.kind === "on") slot.on++;
          else slot.off++;
          byTick.set(e.t, slot);
        }
        for (const [t, { on, off }] of byTick) {
          assert.ok(on <= 1, `${on} noteOns at t=${t}`);
          assert.ok(off <= 1, `${off} noteOffs at t=${t}`);
        }
      },
    ),
  );
});

// Bug 4: every noteOn must be matched by a later noteOff. The old sample()
// skipped the final tick, so a note sounding at end stayed open forever.
test("every noteOn in samplesToEvents output has a later matching noteOff", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      const lookup = bucketed(intervals);
      const endTime =
        intervals.reduce((m, i) => Math.max(m, i.end), 0) + 1;
      const samples = sample(1, endTime, lookup);
      const events = samplesToEvents(samples);
      const held = new Map<number, number>();
      for (const e of events) {
        const k = keyOf(e.channel, e.note);
        if (e.kind === "on") {
          held.set(k, (held.get(k) ?? 0) + 1);
        } else {
          const c = held.get(k) ?? 0;
          assert.ok(c > 0, `noteOff without matching noteOn at t=${e.t}`);
          if (c === 1) held.delete(k);
          else held.set(k, c - 1);
        }
      }
      assert.equal(held.size, 0, `${held.size} note(s) left unclosed`);
    }),
  );
});

// Bug 4, specific shape: a note whose interval ends exactly at endTime must
// have its closing noteOff emitted. The old off-by-one dropped this event.
test("a note ending at endTime still gets a noteOff", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: 0, max: 1000 }),
      fc.integer({ min: 1, max: 500 }),
      fc.integer({ min: 1, max: 127 }),
      (start, len, vel) => {
        const iv: NoteInterval = {
          start,
          end: start + len,
          channel: 0,
          note: 60,
          velocity: vel,
        };
        const lookup = linear([iv]);
        const events = samplesToEvents(sample(1, iv.end, lookup));
        const ons = events.filter((e) => e.kind === "on").length;
        const offs = events.filter((e) => e.kind === "off").length;
        assert.equal(ons, 1, "expected exactly one noteOn");
        assert.equal(offs, 1, "expected exactly one noteOff");
      },
    ),
  );
});

// Bug 3: an echoes-style transform adds content at t + delay, which extends
// past the base composition's endTime. sample() must keep sampling into
// that tail — otherwise events for the echo's tail never reach the output.
test("echoes transform emits events past the original endTime", () => {
  fc.assert(
    fc.property(
      fc.array(arbInterval, { minLength: 1, maxLength: 20 }),
      fc.integer({ min: 5, max: 200 }),
      (raws, delay) => {
        const intervals = raws.map((r, i): NoteInterval => ({
          start: r.start,
          end: r.start + Math.max(1, r.duration),
          channel: i & 0xf,
          note: (i >> 4) & 0x7f,
          velocity: r.velocity,
        }));
        const base = bucketed(intervals);
        const endTime = intervals.reduce((m, iv) => Math.max(m, iv.end), 0);
        // echos(c, delay): merge c(t) with a quieter copy of c(t - delay).
        const echoed: Composition = (t) =>
          mappendSounds(
            base(t),
            mapVelocities(base(t - delay), (v) => Math.max(1, Math.floor(v / 3))),
          );
        const samples = sample(1, endTime, echoed);
        const events = samplesToEvents(samples);
        // The echo of any sounding note at time T within [0, endTime] should
        // sound at T + delay. We expect at least one event at t > endTime.
        const maxEventT = events.reduce(
          (m, e) => Math.max(m, e.t),
          -Infinity,
        );
        assert.ok(
          maxEventT > endTime,
          `echo tail truncated: maxEventT=${maxEventT}, endTime=${endTime}`,
        );
      },
    ),
  );
});

// Bug 2: processMidiToEvents used to default trackIndex=1 and crash when the
// file only had one track. A round-trip via eventsToMidi → writeMidiBytes
// produces exactly this shape (numTracks=1), so it's the crash-reproducer.
test("processMidiToEvents doesn't crash on single-track MIDI", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      const lookup = bucketed(intervals);
      const endTime =
        intervals.reduce((m, i) => Math.max(m, i.end), 0) + 1;
      const events = samplesToEvents(sample(1, endTime, lookup));
      const bytes = writeMidiBytes(eventsToMidi(events));
      // Before the fix this threw: midi.tracks[1] is undefined, so
      // trackAbsoluteTime(undefined) immediately crashed. Now it must not.
      const out = processMidiToEvents(bytes, (base) => base);
      assert.ok(Array.isArray(out.events));
    }),
  );
});

// Bug 2 corner: an explicit out-of-range trackIndex is clamped to a valid
// one. (The alternative — still throwing — would be just as buggy as before.)
test("processMidiToEvents clamps an out-of-range trackIndex", () => {
  const lookup = bucketed([
    { start: 0, end: 10, channel: 0, note: 60, velocity: 100 },
  ]);
  const events = samplesToEvents(sample(1, 11, lookup));
  const bytes = writeMidiBytes(eventsToMidi(events));
  // trackIndex=99 has no hope of existing — must not throw.
  const out = processMidiToEvents(bytes, (base) => base, { trackIndex: 99 });
  assert.ok(Array.isArray(out.events));
});

// ---------- bonus: end-to-end via extractNoteIntervals + trackAbsoluteTime ----------

test("trackAbsoluteTime + extractNoteIntervals round-trips synthetic events", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      // Build a synthetic note track in delta-time form, then run it through
      // the same parsing path the real pipeline uses, and check we get the
      // same intervals back (possibly reordered).
      const events: Array<{ time: number; event: MidiEvent }> = [];
      for (const iv of intervals) {
        events.push({
          time: iv.start,
          event: {
            deltaTime: 0,
            type: "noteOn",
            channel: iv.channel,
            noteNumber: iv.note,
            velocity: iv.velocity,
          },
        });
        events.push({
          time: iv.end,
          event: {
            deltaTime: 0,
            type: "noteOff",
            channel: iv.channel,
            noteNumber: iv.note,
            velocity: 0,
          },
        });
      }
      // Stable sort: noteOn before noteOff at the same tick, so a zero-length
      // note still gets a matching off after its on.
      events.sort((a, b) => {
        if (a.time !== b.time) return a.time - b.time;
        const ao = a.event.type === "noteOn" ? 0 : 1;
        const bo = b.event.type === "noteOn" ? 0 : 1;
        return ao - bo;
      });
      const track: MidiEvent[] = [];
      let prev = 0;
      for (const { time, event } of events) {
        track.push({ ...event, deltaTime: time - prev });
        prev = time;
      }

      const recovered = extractNoteIntervals(trackAbsoluteTime(track));

      // Compare as multisets keyed by (channel, note, start, end, velocity).
      const sortKey = (i: NoteInterval) =>
        `${i.channel}|${i.note}|${i.start}|${i.end}|${i.velocity}`;
      const a = intervals.map(sortKey).sort();
      const b = recovered.map(sortKey).sort();
      assert.deepEqual(b, a);
    }),
  );
});

// ---------- 5. Key encoding ----------

test("keyOf / channelOf / noteOf round-trip", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: 0, max: 15 }),
      fc.integer({ min: 0, max: 127 }),
      (c, n) => {
        const k = keyOf(c, n);
        assert.equal(channelOf(k), c);
        assert.equal(noteOf(k), n);
      },
    ),
  );
});

test("keyOf is injective: distinct (channel, note) pairs map to distinct keys", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: 0, max: 15 }),
      fc.integer({ min: 0, max: 127 }),
      fc.integer({ min: 0, max: 15 }),
      fc.integer({ min: 0, max: 127 }),
      (c1, n1, c2, n2) => {
        if (c1 === c2 && n1 === n2) return;
        assert.notEqual(keyOf(c1, n1), keyOf(c2, n2));
      },
    ),
  );
});

// ---------- 6. Pure combinator laws ----------

test("rationalRemainder(x, y) is in [0, y) for y > 0", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: -10_000, max: 10_000 }),
      fc.integer({ min: 1, max: 2_000 }),
      (x, y) => {
        const r = rationalRemainder(x, y);
        assert.ok(r >= 0 && r < y, `rationalRemainder(${x}, ${y}) = ${r}`);
      },
    ),
  );
});

test("rationalRemainder is periodic with period y", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: -5_000, max: 5_000 }),
      fc.integer({ min: 1, max: 2_000 }),
      (x, y) => {
        assert.equal(rationalRemainder(x, y), rationalRemainder(x + y, y));
        assert.equal(rationalRemainder(x, y), rationalRemainder(x - y, y));
      },
    ),
  );
});

// Arbitrary sound generator for testing MidiSound-returning combinators.
const arbSound = fc
  .array(
    fc.tuple(
      fc.integer({ min: 0, max: 15 }),
      fc.integer({ min: 0, max: 127 }),
      fc.integer({ min: 1, max: 127 }),
    ),
    { maxLength: 10 },
  )
  .map((entries) => {
    const m: MidiSound = new Map();
    for (const [c, n, v] of entries) m.set(keyOf(c, n), v);
    return m;
  });

test("mappendSounds has the empty map as left and right identity", () => {
  fc.assert(
    fc.property(arbSound, (a) => {
      const empty: MidiSound = new Map();
      assert.ok(soundsEqual(mappendSounds(empty, a), a));
      assert.ok(soundsEqual(mappendSounds(a, empty), a));
    }),
  );
});

test("mappendSounds is left-biased: a wins on key collisions", () => {
  fc.assert(
    fc.property(arbSound, arbSound, (a, b) => {
      const out = mappendSounds(a, b);
      // Every key in a keeps a's value.
      for (const [k, v] of a) assert.equal(out.get(k), v);
      // Every key in b that's not in a keeps b's value.
      for (const [k, v] of b) {
        if (!a.has(k)) assert.equal(out.get(k), v);
      }
      // No extra keys.
      for (const k of out.keys()) assert.ok(a.has(k) || b.has(k));
    }),
  );
});

test("mappendSounds is associative", () => {
  fc.assert(
    fc.property(arbSound, arbSound, arbSound, (a, b, c) => {
      const lhs = mappendSounds(mappendSounds(a, b), c);
      const rhs = mappendSounds(a, mappendSounds(b, c));
      assert.ok(
        soundsEqual(lhs, rhs),
        `lhs=${fmtSound(lhs)}, rhs=${fmtSound(rhs)}`,
      );
    }),
  );
});

test("mapVelocities preserves the key set", () => {
  fc.assert(
    fc.property(arbSound, fc.integer({ min: -3, max: 3 }), (s, bump) => {
      const f = (v: number) => v + bump;
      const out = mapVelocities(s, f);
      assert.equal(out.size, s.size);
      for (const [k, v] of s) assert.equal(out.get(k), f(v));
    }),
  );
});

test("mapVelocities with the identity function is the identity", () => {
  fc.assert(
    fc.property(arbSound, (s) => {
      const out = mapVelocities(s, (v) => v);
      assert.ok(soundsEqual(out, s));
    }),
  );
});

// ---------- 7. Time-varying combinator laws ----------

// A deterministic base composition: a single note at (0, 60) sounding during
// [0, 100] at velocity `v`. Simple enough to reason about, expressive enough
// to exercise the time-manipulation combinators.
function singleNote(v: number): Composition {
  return (t) => {
    if (t < 0 || t > 100) return new Map();
    return new Map([[keyOf(0, 60), v]]);
  };
}

test("loopAt(d, c)(t) equals loopAt(d, c)(t + d)", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: 1, max: 500 }),
      fc.integer({ min: -1_000, max: 1_000 }),
      fc.integer({ min: 1, max: 127 }),
      (d, t, v) => {
        const looped = loopAt(d, singleNote(v));
        assert.ok(soundsEqual(looped(t), looped(t + d)));
        assert.ok(soundsEqual(looped(t), looped(t - d)));
      },
    ),
  );
});

test("reversedComposition is an involution on [0, endTime]", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: 1, max: 500 }),
      fc.integer({ min: 1, max: 127 }),
      (endTime, v) => {
        const c = singleNote(v);
        const twiceReversed = reversedComposition(
          reversedComposition(c, endTime),
          endTime,
        );
        for (let t = 0; t <= endTime; t += Math.max(1, Math.floor(endTime / 20))) {
          assert.ok(
            soundsEqual(twiceReversed(t), c(t)),
            `mismatch at t=${t}`,
          );
        }
      },
    ),
  );
});

test("reversedComposition reflects around endTime: c'(e - t) == c(t)", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: 1, max: 500 }),
      fc.integer({ min: 1, max: 127 }),
      (endTime, v) => {
        const c = singleNote(v);
        const rev = reversedComposition(c, endTime);
        for (let t = 0; t <= endTime; t += Math.max(1, Math.floor(endTime / 20))) {
          assert.ok(soundsEqual(rev(endTime - t), c(t)));
        }
      },
    ),
  );
});

test("flicker produces either c(t) or empty for every t", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: 1, max: 127 }),
      fc.integer({ min: -500, max: 2_000 }),
      (v, t) => {
        const c = singleNote(v);
        const f = flicker(c);
        const s = f(t);
        const base = c(t);
        const isEmpty = s.size === 0;
        const isBase = soundsEqual(s, base);
        assert.ok(
          isEmpty || isBase,
          `flicker(c)(${t}) is neither empty nor c(t)`,
        );
      },
    ),
  );
});

test("flicker alternates every 120 ticks: on for [0,120), off for [120,240), ...", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: 1, max: 127 }),
      fc.integer({ min: 0, max: 30 }),
      fc.integer({ min: 0, max: 119 }),
      (v, period, offset) => {
        const c = singleNote(v);
        const t = period * 120 + offset;
        if (t > 100) return; // outside base's sounding range, test would be vacuous
        const s = flicker(c)(t);
        if (period % 2 === 0) {
          assert.ok(soundsEqual(s, c(t)), `expected c(t) in 'on' phase at t=${t}`);
        } else {
          assert.equal(s.size, 0, `expected empty in 'off' phase at t=${t}`);
        }
      },
    ),
  );
});

// ---------- 8. Event ordering ----------

test("samplesToEvents output is non-decreasing in time", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      const lookup = bucketed(intervals);
      const endTime =
        intervals.reduce((m, i) => Math.max(m, i.end), 0) + 1;
      const events = samplesToEvents(sample(1, endTime, lookup));
      for (let i = 1; i < events.length; i++) {
        assert.ok(
          events[i].t >= events[i - 1].t,
          `t went backward: events[${i - 1}].t=${events[i - 1].t}, events[${i}].t=${events[i].t}`,
        );
      }
    }),
  );
});

test("at a given tick, samplesToEvents emits all offs before any ons", () => {
  // This matters for velocity changes: the old-velocity noteOff must be
  // processed before the new-velocity noteOn, otherwise downstream consumers
  // (like smplr) see on→off and the note is silent.
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      const lookup = bucketed(intervals);
      const endTime =
        intervals.reduce((m, i) => Math.max(m, i.end), 0) + 1;
      const events = samplesToEvents(sample(1, endTime, lookup));
      let curT = -Infinity;
      let seenOnAtT = false;
      for (const e of events) {
        if (e.t !== curT) {
          curT = e.t;
          seenOnAtT = false;
        }
        if (e.kind === "on") seenOnAtT = true;
        else if (e.kind === "off" && seenOnAtT) {
          assert.fail(`off-after-on at t=${curT}`);
        }
      }
    }),
  );
});

test("samplesToEvents emits equal counts of ons and offs", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      const lookup = bucketed(intervals);
      const endTime =
        intervals.reduce((m, i) => Math.max(m, i.end), 0) + 1;
      const events = samplesToEvents(sample(1, endTime, lookup));
      const ons = events.filter((e) => e.kind === "on").length;
      const offs = events.filter((e) => e.kind === "off").length;
      assert.equal(ons, offs);
    }),
  );
});

// ---------- 9. Lookup: extra coverage ----------

test("lookups return empty for probes strictly before any interval starts", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      if (intervals.length === 0) return;
      const minStart = intervals.reduce(
        (m, i) => Math.min(m, i.start),
        Infinity,
      );
      const t = minStart - 1;
      // All four strategies should agree and return empty.
      for (const build of [linear, sortedScan, bucketed, segmentTree]) {
        assert.equal(build(intervals)(t).size, 0);
      }
    }),
  );
});

test("lookups isolate different (channel, note) pairs at overlapping times", () => {
  // Two intervals that definitely overlap at t=50 but differ in (channel, note).
  // Both must appear at t=50; neither should overwrite the other.
  fc.assert(
    fc.property(
      fc.integer({ min: 0, max: 15 }),
      fc.integer({ min: 0, max: 127 }),
      fc.integer({ min: 0, max: 15 }),
      fc.integer({ min: 0, max: 127 }),
      fc.integer({ min: 1, max: 127 }),
      fc.integer({ min: 1, max: 127 }),
      (c1, n1, c2, n2, v1, v2) => {
        fc.pre(c1 !== c2 || n1 !== n2);
        const intervals: NoteInterval[] = [
          { start: 0, end: 100, channel: c1, note: n1, velocity: v1 },
          { start: 25, end: 75, channel: c2, note: n2, velocity: v2 },
        ];
        for (const build of [linear, sortedScan, bucketed, segmentTree]) {
          const s = build(intervals)(50);
          assert.equal(s.get(keyOf(c1, n1)), v1);
          assert.equal(s.get(keyOf(c2, n2)), v2);
          assert.equal(s.size, 2);
        }
      },
    ),
  );
});

test("lookups return a note at a zero-duration interval's tick", () => {
  fc.assert(
    fc.property(
      fc.integer({ min: 0, max: 5_000 }),
      fc.integer({ min: 0, max: 15 }),
      fc.integer({ min: 0, max: 127 }),
      fc.integer({ min: 1, max: 127 }),
      (t, c, n, v) => {
        const iv: NoteInterval = { start: t, end: t, channel: c, note: n, velocity: v };
        for (const build of [linear, sortedScan, bucketed, segmentTree]) {
          const s = build([iv])(t);
          assert.equal(s.get(keyOf(c, n)), v, `at t=${t} with build ${build.name}`);
        }
      },
    ),
  );
});

// ---------- 10. Round-trip properties ----------

test("writeMidiBytes / parseMidiBytes is a structural round-trip", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      const lookup = bucketed(intervals);
      const endTime =
        intervals.reduce((m, i) => Math.max(m, i.end), 0) + 1;
      const events = samplesToEvents(sample(1, endTime, lookup));
      const md = eventsToMidi(events);
      const bytes = writeMidiBytes(md);
      const parsed = parseMidiBytes(bytes);
      // Round-tripping the same object twice must be stable.
      const bytes2 = writeMidiBytes(parsed);
      assert.deepEqual(Array.from(bytes), Array.from(bytes2));
    }),
  );
});

test("eventsToIntervals ∘ samplesToEvents recovers (channel, note, velocity, start)", () => {
  // End may shift by ±1 tick due to how the sampling closes intervals at the
  // first empty tick past the note. We assert on the stable subset: each
  // input interval appears in the output with matching (c, n, v, start).
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      if (intervals.length === 0) return;
      const lookup = bucketed(intervals);
      const endTime =
        intervals.reduce((m, i) => Math.max(m, i.end), 0) + 1;
      const events = samplesToEvents(sample(1, endTime, lookup));
      const recovered = eventsToIntervals(events);
      // Multisets of (channel, note, velocity, start).
      const key = (i: NoteInterval) =>
        `${i.channel}|${i.note}|${i.velocity}|${i.start}`;
      const input = intervals.map(key).sort();
      const output = recovered.map(key).sort();
      assert.deepEqual(output, input);
    }),
  );
});

test("processMidi identity transform preserves every input note", () => {
  fc.assert(
    fc.property(arbIntervals, (intervals) => {
      if (intervals.length === 0) return;
      // Build a MIDI from the intervals and run processMidiToEvents with the
      // identity transform. Every input note must appear in the output (though
      // end may shift by 1 tick because of sampling closure — see above).
      const lookup = bucketed(intervals);
      const endTime =
        intervals.reduce((m, i) => Math.max(m, i.end), 0) + 1;
      const inputEvents = samplesToEvents(sample(1, endTime, lookup));
      const inputBytes = writeMidiBytes(eventsToMidi(inputEvents));
      const out = processMidiToEvents(inputBytes, (base) => base);
      const outIntervals = eventsToIntervals(out.events);

      const key = (i: NoteInterval) =>
        `${i.channel}|${i.note}|${i.velocity}|${i.start}`;
      const a = intervals.map(key).sort();
      const b = outIntervals.map(key).sort();
      assert.deepEqual(b, a);
    }),
  );
});
