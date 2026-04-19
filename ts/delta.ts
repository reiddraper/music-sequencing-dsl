// Lossless diff between two Maps, used to detect note changes between samples.

export type DeltaUnit<V> = { old: V; new: V };

export type Delta<V> =
  | { tag: "Same"; value: V }
  | { tag: "Old"; value: V }
  | { tag: "New"; value: V }
  | { tag: "Delta"; value: DeltaUnit<V> };

export function diff<K, V>(
  m1: Map<K, V>,
  m2: Map<K, V>,
  eq: (a: V, b: V) => boolean = (a, b) => a === b,
): Map<K, Delta<V>> {
  const result = new Map<K, Delta<V>>();
  for (const [k, v1] of m1) {
    if (m2.has(k)) {
      const v2 = m2.get(k)!;
      result.set(
        k,
        eq(v1, v2)
          ? { tag: "Same", value: v1 }
          : { tag: "Delta", value: { old: v1, new: v2 } },
      );
    } else {
      result.set(k, { tag: "Old", value: v1 });
    }
  }
  for (const [k, v2] of m2) {
    if (!m1.has(k)) {
      result.set(k, { tag: "New", value: v2 });
    }
  }
  return result;
}

export function toOld<K, V>(d: Map<K, Delta<V>>): Map<K, V> {
  const out = new Map<K, V>();
  for (const [k, v] of d) {
    if (v.tag === "Old") out.set(k, v.value);
    else if (v.tag === "Delta") out.set(k, v.value.old);
  }
  return out;
}

export function toNew<K, V>(d: Map<K, Delta<V>>): Map<K, V> {
  const out = new Map<K, V>();
  for (const [k, v] of d) {
    if (v.tag === "New") out.set(k, v.value);
    else if (v.tag === "Delta") out.set(k, v.value.new);
  }
  return out;
}

export function toDelta<K, V>(d: Map<K, Delta<V>>): Map<K, DeltaUnit<V>> {
  const out = new Map<K, DeltaUnit<V>>();
  for (const [k, v] of d) {
    if (v.tag === "Delta") out.set(k, v.value);
  }
  return out;
}
