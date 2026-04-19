// Alternative lookup strategies for "what notes are sounding at time t?"
// All four take a list of NoteInterval and return a (t) => MidiSound function.
//
// They are interchangeable; perf.ts benches them against each other.

import {
  keyOf,
  type Key,
  type MidiSound,
  type NoteInterval,
} from "./core";

export type Lookup = (t: number) => MidiSound;
export type LookupBuilder = (intervals: NoteInterval[]) => Lookup;

// 1. LINEAR — the baseline. Touch every interval on every query.
export const linear: LookupBuilder = (intervals) => {
  return (t) => {
    const out: MidiSound = new Map();
    for (const i of intervals) {
      if (t >= i.start && t <= i.end) {
        out.set(keyOf(i.channel, i.note), i.velocity);
      }
    }
    return out;
  };
};

// 2. SORTED + binary search upper bound on `start`. We sort by start, then on
//    each query find the first interval with start > t and only scan the prefix.
//    Worst case still O(n) (every interval starts before t), but for typical
//    music it cuts the work substantially.
export const sortedScan: LookupBuilder = (intervals) => {
  const sorted = [...intervals].sort((a, b) => a.start - b.start);
  const starts = sorted.map((i) => i.start);
  return (t) => {
    // upperBound: first index with starts[i] > t
    let lo = 0;
    let hi = starts.length;
    while (lo < hi) {
      const mid = (lo + hi) >>> 1;
      if (starts[mid] <= t) lo = mid + 1;
      else hi = mid;
    }
    const out: MidiSound = new Map();
    for (let i = 0; i < lo; i++) {
      const iv = sorted[i];
      if (t <= iv.end) {
        out.set(keyOf(iv.channel, iv.note), iv.velocity);
      }
    }
    return out;
  };
};

// 3. BUCKETED — split [0, maxEnd] into fixed-size buckets and put each interval
//    in every bucket it overlaps. Query is bucketIndex(t) → iterate that bucket.
//    Bucket size is heuristic: aim for ~few intervals per bucket on average.
export const bucketed: LookupBuilder = (intervals) => {
  if (intervals.length === 0) return () => new Map();
  let maxEnd = 0;
  for (const i of intervals) if (i.end > maxEnd) maxEnd = i.end;

  // Aim for roughly sqrt(n) buckets so insertion + query are balanced.
  // Average interval count per bucket ≈ (intervals × avgLen) / maxEnd × bucketSize.
  // Heuristic: bucket size = max(1, maxEnd / (4 * sqrt(n))).
  const bucketSize = Math.max(
    1,
    Math.floor(maxEnd / (4 * Math.sqrt(intervals.length))) || 1,
  );
  const numBuckets = Math.floor(maxEnd / bucketSize) + 1;
  const buckets: NoteInterval[][] = Array.from(
    { length: numBuckets },
    () => [],
  );
  for (const iv of intervals) {
    const a = Math.floor(iv.start / bucketSize);
    const b = Math.min(numBuckets - 1, Math.floor(iv.end / bucketSize));
    for (let k = a; k <= b; k++) buckets[k].push(iv);
  }
  return (t) => {
    const out: MidiSound = new Map();
    if (t < 0 || t > maxEnd) return out;
    const bucket = buckets[Math.floor(t / bucketSize)];
    if (!bucket) return out;
    for (const iv of bucket) {
      if (t >= iv.start && t <= iv.end) {
        out.set(keyOf(iv.channel, iv.note), iv.velocity);
      }
    }
    return out;
  };
};

// 4. SEGMENT TREE — port of Data/SegmentTree.hs. Build atomic segments
//    between consecutive endpoints, then a balanced binary tree over them.
//    Each interval is inserted by tagging the canonical covering nodes.
//    Query walks root → leaf accumulating tags.
export const segmentTree: LookupBuilder = (intervals) => {
  if (intervals.length === 0) return () => new Map();

  // Use half-open atomic segments [endpoints[i], endpoints[i+1]).
  // For an interval [start, end] (closed), the half-open equivalent is
  // [start, end + 1).
  const endpointSet = new Set<number>();
  for (const iv of intervals) {
    endpointSet.add(iv.start);
    endpointSet.add(iv.end + 1);
  }
  const endpoints = [...endpointSet].sort((a, b) => a - b);
  const m = endpoints.length - 1; // number of atomic segments

  // Implicit binary tree, 1-indexed. Each node holds either null or a
  // Map<Key, velocity> with the entries contributed by intervals whose
  // canonical decomposition includes this node.
  const tags: Array<Map<Key, number> | null> = new Array(4 * m).fill(null);

  function insert(
    node: number,
    lo: number,
    hi: number, // node covers atomic segments [lo, hi)
    ivLo: number,
    ivHi: number,
    key: Key,
    vel: number,
  ) {
    if (ivHi <= lo || hi <= ivLo) return; // disjoint
    if (ivLo <= lo && hi <= ivHi) {
      // node fully inside the interval — tag it
      let tag = tags[node];
      if (!tag) {
        tag = new Map();
        tags[node] = tag;
      }
      tag.set(key, vel);
      return;
    }
    const mid = (lo + hi) >>> 1;
    insert(2 * node, lo, mid, ivLo, ivHi, key, vel);
    insert(2 * node + 1, mid, hi, ivLo, ivHi, key, vel);
  }

  // Translate each interval's tick range to atomic-segment indices.
  // endpoints[a] == iv.start and endpoints[b] == iv.end + 1, so the interval
  // covers atomic segments [a, b).
  function lowerBoundIdx(value: number): number {
    let lo = 0;
    let hi = endpoints.length;
    while (lo < hi) {
      const mid = (lo + hi) >>> 1;
      if (endpoints[mid] < value) lo = mid + 1;
      else hi = mid;
    }
    return lo;
  }

  for (const iv of intervals) {
    const a = lowerBoundIdx(iv.start);
    const b = lowerBoundIdx(iv.end + 1);
    insert(1, 0, m, a, b, keyOf(iv.channel, iv.note), iv.velocity);
  }

  return (t) => {
    const out: MidiSound = new Map();
    // Find which atomic segment contains t: largest i with endpoints[i] <= t.
    let lo = 0;
    let hi = endpoints.length;
    while (lo < hi) {
      const mid = (lo + hi) >>> 1;
      if (endpoints[mid] <= t) lo = mid + 1;
      else hi = mid;
    }
    const idx = lo - 1;
    if (idx < 0 || idx >= m) return out;
    // Walk root → leaf, merging tags on the way down.
    let node = 1;
    let segLo = 0;
    let segHi = m;
    // Merging order: we want left-biased semantics (newer wins) consistent with
    // the rest of the codebase. Here all tags on the path apply, and there's
    // at most one entry per (channel, note) per interval, so simple set is fine.
    while (true) {
      const tag = tags[node];
      if (tag) {
        for (const [k, v] of tag) out.set(k, v);
      }
      if (segHi - segLo === 1) break;
      const mid = (segLo + segHi) >>> 1;
      if (idx < mid) {
        node = 2 * node;
        segHi = mid;
      } else {
        node = 2 * node + 1;
        segLo = mid;
      }
    }
    return out;
  };
};
