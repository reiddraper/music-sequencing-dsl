// Node entry point. Reads gnossienne-1.mid, applies a composition, writes test.mid.
import { readFileSync, writeFileSync } from "node:fs";
import {
  channelOf,
  flicker,
  midiToComposition,
  noteOf,
  parseMidiBytes,
  processMidi,
  type MidiSound,
} from "./core";

function formatSound(s: MidiSound): string {
  if (s.size === 0) return "fromList []";
  const parts: string[] = [];
  for (const [k, v] of s) {
    parts.push(`((${channelOf(k)},${noteOf(k)}),${v})`);
  }
  return `fromList [${parts.join(",")}]`;
}

function main() {
  const bytes = readFileSync("gnossienne-1.mid");

  // Print parity-with-Haskell debug output.
  const midi = parseMidiBytes(bytes);
  console.log("Ticks per beat:");
  console.log(midi.header.ticksPerBeat);

  const trackAbsolute = (() => {
    let t = 0;
    return midi.tracks[1].map((e) => ({ time: (t += e.deltaTime), event: e }));
  })();
  const baseComposition = midiToComposition(trackAbsolute);
  console.log("What's happening at 1900");
  console.log(formatSound(baseComposition(1900)));

  const out = processMidi(bytes, (base, _endTime) => flicker(base));
  writeFileSync("test.mid", out);
}

main();
