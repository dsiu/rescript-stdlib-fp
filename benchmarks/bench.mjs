import { performance, PerformanceObserver } from "node:perf_hooks";
import { execFileSync } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

import * as Arr from "../src/Stdlib__Array.res.mjs";
import * as Lst from "../src/Stdlib__List.res.mjs";
import * as Str from "../src/Stdlib__String.res.mjs";
import * as MathExt from "../src/Stdlib__Math.res.mjs";
import * as Fn from "../src/Stdlib__Function.res.mjs";
import * as Opt from "../src/Stdlib__Option.res.mjs";
import * as Res from "../src/Stdlib__Result.res.mjs";
import * as MapExt from "../src/Stdlib__Map.res.mjs";
import * as SetExt from "../src/Stdlib__Set.res.mjs";
import * as ImmMap from "../src/Stdlib__ImmutableMap.res.mjs";
import * as ImmSet from "../src/Stdlib__ImmutableSet.res.mjs";
import * as Ser from "../src/Stdlib__Serializable.res.mjs";
import * as JSONSer from "../src/Stdlib__JSONSerializable.res.mjs";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const WARMUP = 5;
const RUNS = 11;
const MEM_RUNS = 3;
const MIN_SAMPLE_MS = 5;
const MAX_ITERS = 100_000;

let gcCount = 0;
const gcObserver = new PerformanceObserver((list) => {
  gcCount += list.getEntries().length;
});
gcObserver.observe({ entryTypes: ["gc"] });

function medianNum(arr) {
  const s = [...arr].sort((a, b) => a - b);
  return s[Math.floor(s.length / 2)];
}

function measureAllocMB(fn) {
  if (!global.gc) return null;
  const samples = [];
  for (let i = 0; i < MEM_RUNS; i++) {
    global.gc();
    global.gc();
    const gcBefore = gcCount;
    const before = process.memoryUsage().heapUsed;
    const res = fn();
    const after = process.memoryUsage().heapUsed;
    if (res === undefined) throw new Error("unexpected undefined result during alloc measurement");
    if (gcCount === gcBefore) {
      samples.push(Math.max(0, (after - before) / 1048576));
    }
  }
  if (samples.length === 0) return null;
  return Number(medianNum(samples).toFixed(2));
}

function measureRetainedMB(retainFn) {
  if (!global.gc || !retainFn) return null;
  const samples = [];
  for (let i = 0; i < MEM_RUNS; i++) {
    globalThis.__benchRetain = null;
    global.gc();
    global.gc();
    const before = process.memoryUsage().heapUsed;
    globalThis.__benchRetain = retainFn();
    global.gc();
    global.gc();
    const after = process.memoryUsage().heapUsed;
    if (globalThis.__benchRetain == null) throw new Error("unexpected null retained object");
    samples.push(Math.max(0, (after - before) / 1048576));
    globalThis.__benchRetain = null;
  }
  return Number(medianNum(samples).toFixed(2));
}

function parseArgs(argv) {
  const opts = { save: null, compare: null, filter: null };
  for (let i = 0; i < argv.length; i++) {
    if (argv[i] === "--save" && argv[i + 1]) opts.save = argv[++i];
    else if (argv[i] === "--compare" && argv[i + 1]) opts.compare = argv[++i];
    else if (argv[i] === "--filter" && argv[i + 1]) opts.filter = new RegExp(argv[++i], "i");
  }
  return opts;
}

function getGitInfo() {
  try {
    const commit = execFileSync("git", ["rev-parse", "--short", "HEAD"], { cwd: __dirname, encoding: "utf8" }).trim();
    const branch = execFileSync("git", ["rev-parse", "--abbrev-ref", "HEAD"], { cwd: __dirname, encoding: "utf8" }).trim();
    return { branch, commit };
  } catch {
    return { branch: "unknown", commit: "unknown" };
  }
}

function stats(samples) {
  const s = [...samples].sort((a, b) => a - b);
  return {
    minMs: Number(s[0].toFixed(5)),
    medianMs: Number(s[Math.floor(s.length / 2)].toFixed(5)),
    maxMs: Number(s[s.length - 1].toFixed(5)),
  };
}

function fmtMs(ms) {
  return ms < 1 ? ms.toFixed(4) : ms.toFixed(2);
}

function calibrateIters(fn, checksum, name) {
  let iters = 1;
  while (iters < MAX_ITERS) {
    const t0 = performance.now();
    for (let i = 0; i < iters; i++) {
      const res = fn();
      if (res !== checksum) throw new Error(`Checksum mismatch in ${name}: ${res} vs ${checksum}`);
    }
    const elapsed = performance.now() - t0;
    if (elapsed >= MIN_SAMPLE_MS) return iters;
    if (elapsed < 0.05) {
      iters = Math.min(MAX_ITERS, iters * 10);
    } else {
      const scaled = Math.ceil((iters * MIN_SAMPLE_MS) / elapsed);
      iters = Math.min(MAX_ITERS, Math.max(iters * 2, scaled));
    }
  }
  return iters;
}

// --- Shared deterministic datasets ---
const N_MAP = 50_000;
const ints50k = Array.from({ length: N_MAP }, (_, i) => i - 25_000);
const ints10k = Array.from({ length: 10_000 }, (_, i) => i);
const ints1k = ints10k.slice(0, 1_000);
const ints50 = ints10k.slice(0, 50);
const dupInts2k = Array.from({ length: 2_000 }, (_, i) => i % 200);
const matrix100 = Array.from({ length: 100 }, (_, r) => Array.from({ length: 100 }, (_, c) => r * 100 + c));
const list5k = Lst.fromArray(Array.from({ length: 5_000 }, (_, i) => i));
const listMatrix50 = Lst.fromArray(
  Array.from({ length: 50 }, (_, r) => Lst.fromArray(Array.from({ length: 50 }, (_, c) => r * 50 + c)))
);
const pairs50k = Array.from({ length: N_MAP }, (_, i) => [(i % 500) - 250, Math.floor(i / 500) - 50]);
const pairs25kA = pairs50k.slice(0, 25_000);
const pairs25kB = pairs50k.slice(12_500, 37_500);
const pairEntries50k = pairs50k.map((p, i) => [p, i]);
const intStrings50k = Array.from({ length: N_MAP }, (_, i) => [i - 25_000, `node:${i % 1000}:val`]);
const stringInts50k = Array.from({ length: N_MAP }, (_, i) => [`node:${i % 1000}:val`, i - 25_000]);
const triples50k = Array.from({ length: N_MAP }, (_, i) => [(i % 100) - 50, ((i / 100) | 0) % 100 - 50, (i / 10000) | 0]);
const intArrays20k = Array.from({ length: 20_000 }, (_, i) => [i % 100, (i * 7) % 100, (i * 13) % 100, i]);
const sampleText = Array.from({ length: 500 }, (_, i) => `word${i} alpha beta gamma`).join(" ");
const someArr10k = ints10k.map((n) => n);
const okArr10k = ints10k.map((n) => Res.ok(n));

const preMapIntInt = MapExt.Key.Tuple2.IntInt.fromArray(pairEntries50k);
const preMapIntString = MapExt.Key.Tuple2.IntString.fromArray(intStrings50k.map((k, i) => [k, i]));
const preMapStringInt = MapExt.Key.Tuple2.StringInt.fromArray(stringInts50k.map((k, i) => [k, i]));
const preMapIntIntInt = MapExt.Key.Tuple3.IntIntInt.fromArray(triples50k.map((k, i) => [k, i]));
const preSetIntA = SetExt.Value.Int.fromArray(ints50k.slice(0, 25_000));
const preSetIntB = SetExt.Value.Int.fromArray(ints50k.slice(12_500, 37_500));
const preSetIntInt = SetExt.Value.Tuple2.IntInt.fromArray(pairs50k);
const preSetIntIntA = SetExt.Value.Tuple2.IntInt.fromArray(pairs25kA);
const preSetIntIntB = SetExt.Value.Tuple2.IntInt.fromArray(pairs25kB);
const preImmMapInt1k = ImmMap.Key.Int.fromArray(ints1k.map((k, i) => [k, i]));
const preImmSetIntA = ImmSet.Value.Int.fromArray(ints50k.slice(0, 25_000));
const preImmSetIntB = ImmSet.Value.Int.fromArray(ints50k.slice(12_500, 37_500));

const SerTuple2 = Ser.MakeTuple2(JSONSer.Int)(JSONSer.$$String);
const SerArrayInt = Ser.MakeArray(JSONSer.Int);

function runGridBFS() {
  const W = 100, H = 100;
  const dist = MapExt.Key.Tuple2.IntInt.make();
  const visited = SetExt.Value.Tuple2.IntInt.make();
  const queue = [[0, 0]];
  let head = 0;
  MapExt.Key.Tuple2.IntInt.set(dist, [0, 0], 0);
  SetExt.Value.Tuple2.IntInt.add(visited, [0, 0]);
  const dirs = [[1, 0], [-1, 0], [0, 1], [0, -1]];
  while (head < queue.length) {
    const cur = queue[head++];
    const d = MapExt.Key.Tuple2.IntInt.get(dist, cur);
    for (let i = 0; i < 4; i++) {
      const nx = cur[0] + dirs[i][0];
      const ny = cur[1] + dirs[i][1];
      if (nx >= 0 && nx < W && ny >= 0 && ny < H) {
        const next = [nx, ny];
        if (!SetExt.Value.Tuple2.IntInt.has(visited, next)) {
          SetExt.Value.Tuple2.IntInt.add(visited, next);
          MapExt.Key.Tuple2.IntInt.set(dist, next, d + 1);
          queue.push(next);
        }
      }
    }
  }
  return MapExt.Key.Tuple2.IntInt.get(dist, [W - 1, H - 1]) + SetExt.Value.Tuple2.IntInt.size(visited);
}

const benchmarks = [
  // --- Array ---
  {
    name: "Array.scanl (1k)",
    fn: () => {
      const out = Arr.scanl(ints1k, 0, (a, b) => a + b);
      return out[out.length - 1];
    },
  },
  {
    name: "Array.span (10k)",
    fn: () => {
      const [a, b] = Arr.span(ints10k, (x) => x < 5000);
      return a.length * 100000 + b.length;
    },
  },
  {
    name: "Array.uniq (2k, 200 unique)",
    fn: () => Arr.uniq(dupInts2k).length,
  },
  {
    name: "Array.transpose (100x100)",
    fn: () => {
      const t = Arr.transpose(matrix100);
      return t.length * 10000 + t[99][0];
    },
    retain: () => Arr.transpose(matrix100),
  },
  {
    name: "Array.zipWith (10k)",
    fn: () => {
      const z = Arr.zipWith(ints10k, ints10k, (a, b) => a + b);
      return z[z.length - 1];
    },
  },
  {
    name: "Array.combination2 (50x50)",
    fn: () => Arr.combination2(ints50, ints50, (x, y) => x + y).length,
  },
  {
    name: "Array.chunksOf (10k, size 7)",
    fn: () => Arr.chunksOf(ints10k, 7).length,
  },

  // --- List ---
  {
    name: "List.fromArray + toArray (5k)",
    fn: () => Lst.toArray(Lst.fromArray(ints10k.slice(0, 5000))).length,
    retain: () => Lst.fromArray(ints10k.slice(0, 5000)),
  },
  {
    name: "List.takeWhile + dropWhile (5k)",
    fn: () => Lst.length(Lst.takeWhile(list5k, (x) => x < 2500)) + Lst.length(Lst.dropWhile(list5k, (x) => x < 2500)),
  },
  {
    name: "List.transpose (50x50)",
    fn: () => Lst.length(Lst.transpose(listMatrix50)),
  },

  // --- String ---
  {
    name: "String.words + reverse (2k words)",
    fn: () => Str.words(sampleText).length + Str.reverse(sampleText).length,
  },

  // --- Math ---
  {
    name: "Math.gcd + lcm Int (50k)",
    fn: () => {
      let s = 0;
      for (let i = 1; i <= 50_000; i++) s += MathExt.gcd(i * 12, i * 18) + MathExt.lcm(i % 97 + 1, i % 53 + 1);
      return s;
    },
  },
  {
    name: "Math.BigInt.gcd + lcm (20k)",
    fn: () => {
      let s = 0n;
      for (let i = 1n; i <= 20_000n; i++) {
        s += MathExt.$$BigInt.gcd(i * 12n, i * 18n) + MathExt.$$BigInt.lcm((i % 97n) + 1n, (i % 53n) + 1n);
      }
      return Number(s % 1_000_000_007n);
    },
  },

  // --- Function / Option / Result ---
  {
    name: "Function.compose + applyWhen (50k)",
    fn: () => {
      const f = (x) => x * 2;
      const g = (x) => x + 1;
      const composed = Fn.andThen(f, g);
      let s = 0;
      for (let i = 0; i < 50_000; i++) s += Fn.applyWhen((i & 1) === 0, composed)(i);
      return s;
    },
  },
  {
    name: "Option.all (10k)",
    fn: () => Opt.all(someArr10k).length,
  },
  {
    name: "Result.all (10k)",
    fn: () => Res.all(okArr10k)._0.length,
  },

  // --- Serializable ---
  {
    name: "Serializable.MakeTuple2(Int,String) (20k)",
    fn: () => {
      let s = 0;
      for (let i = 0; i < 20_000; i++) {
        const enc = SerTuple2.toString(intStrings50k[i]);
        const dec = SerTuple2.fromString(enc);
        s += dec[0] + dec[1].length;
      }
      return s;
    },
  },
  {
    name: "Serializable.MakeArray(Int) (10k)",
    fn: () => {
      let s = 0;
      for (let i = 0; i < 10_000; i++) {
        const enc = SerArrayInt.toString(intArrays20k[i]);
        const dec = SerArrayInt.fromString(enc);
        s += dec.length + dec[0];
      }
      return s;
    },
  },

  // --- Map ---
  {
    name: "Map.Key.Int set+get (50k)",
    fn: () => {
      const m = MapExt.Key.Int.make();
      for (let i = 0; i < N_MAP; i++) MapExt.Key.Int.set(m, ints50k[i], i);
      let s = 0;
      for (let i = 0; i < N_MAP; i++) s += MapExt.Key.Int.get(m, ints50k[i]) ?? 0;
      return s;
    },
    retain: () => {
      const m = MapExt.Key.Int.make();
      for (let i = 0; i < N_MAP; i++) MapExt.Key.Int.set(m, ints50k[i], i);
      return m;
    },
  },
  {
    name: "Map.Key.Tuple2.IntInt set (50k)",
    fn: () => {
      const m = MapExt.Key.Tuple2.IntInt.make();
      for (let i = 0; i < N_MAP; i++) MapExt.Key.Tuple2.IntInt.set(m, pairs50k[i], i);
      return MapExt.Key.Tuple2.IntInt.size(m);
    },
    retain: () => {
      const m = MapExt.Key.Tuple2.IntInt.make();
      for (let i = 0; i < N_MAP; i++) MapExt.Key.Tuple2.IntInt.set(m, pairs50k[i], i);
      return m;
    },
  },
  {
    name: "Map.Key.Tuple2.IntInt get (50k)",
    fn: () => {
      let s = 0;
      for (let i = 0; i < N_MAP; i++) s += MapExt.Key.Tuple2.IntInt.get(preMapIntInt, pairs50k[i]) ?? 0;
      return s;
    },
  },
  {
    name: "Map.Key.Tuple2.IntInt forEachWithKey (50k)",
    fn: () => {
      let s = 0;
      MapExt.Key.Tuple2.IntInt.forEachWithKey(preMapIntInt, (v, k) => { s += k[0] + k[1] + v; });
      return s;
    },
  },
  {
    name: "Map.Key.Tuple2.IntInt fromIterator (50k)",
    fn: () => MapExt.Key.Tuple2.IntInt.size(MapExt.Key.Tuple2.IntInt.fromIterator(pairEntries50k.values())),
  },
  {
    name: "Map.Key.Tuple2.IntString set+get (50k)",
    fn: () => {
      const m = MapExt.Key.Tuple2.IntString.make();
      for (let i = 0; i < N_MAP; i++) MapExt.Key.Tuple2.IntString.set(m, intStrings50k[i], i);
      let s = 0;
      for (let i = 0; i < N_MAP; i++) s += MapExt.Key.Tuple2.IntString.get(m, intStrings50k[i]) ?? 0;
      return s;
    },
    retain: () => {
      const m = MapExt.Key.Tuple2.IntString.make();
      for (let i = 0; i < N_MAP; i++) MapExt.Key.Tuple2.IntString.set(m, intStrings50k[i], i);
      return m;
    },
  },
  {
    name: "Map.Key.Tuple2.IntString forEachWithKey (50k)",
    fn: () => {
      let s = 0;
      MapExt.Key.Tuple2.IntString.forEachWithKey(preMapIntString, (v, k) => { s += k[0] + k[1].length + v; });
      return s;
    },
  },
  {
    name: "Map.Key.Tuple2.StringInt set+get (50k)",
    fn: () => {
      const m = MapExt.Key.Tuple2.StringInt.make();
      for (let i = 0; i < N_MAP; i++) MapExt.Key.Tuple2.StringInt.set(m, stringInts50k[i], i);
      let s = 0;
      for (let i = 0; i < N_MAP; i++) s += MapExt.Key.Tuple2.StringInt.get(m, stringInts50k[i]) ?? 0;
      return s;
    },
    retain: () => {
      const m = MapExt.Key.Tuple2.StringInt.make();
      for (let i = 0; i < N_MAP; i++) MapExt.Key.Tuple2.StringInt.set(m, stringInts50k[i], i);
      return m;
    },
  },
  {
    name: "Map.Key.Tuple2.StringInt forEachWithKey (50k)",
    fn: () => {
      let s = 0;
      MapExt.Key.Tuple2.StringInt.forEachWithKey(preMapStringInt, (v, k) => { s += k[0].length + k[1] + v; });
      return s;
    },
  },
  {
    name: "Map.Key.Tuple3.IntIntInt set+get (50k)",
    fn: () => {
      const m = MapExt.Key.Tuple3.IntIntInt.make();
      for (let i = 0; i < N_MAP; i++) MapExt.Key.Tuple3.IntIntInt.set(m, triples50k[i], i);
      let s = 0;
      for (let i = 0; i < N_MAP; i++) s += MapExt.Key.Tuple3.IntIntInt.get(m, triples50k[i]) ?? 0;
      return s;
    },
    retain: () => {
      const m = MapExt.Key.Tuple3.IntIntInt.make();
      for (let i = 0; i < N_MAP; i++) MapExt.Key.Tuple3.IntIntInt.set(m, triples50k[i], i);
      return m;
    },
  },
  {
    name: "Map.Key.Tuple3.IntIntInt forEachWithKey (50k)",
    fn: () => {
      let s = 0;
      MapExt.Key.Tuple3.IntIntInt.forEachWithKey(preMapIntIntInt, (v, k) => { s += k[0] + k[1] + k[2] + v; });
      return s;
    },
  },
  {
    name: "Map.Key.Array.Int set+get (20k)",
    fn: () => {
      const m = MapExt.Key.$$Array.Int.make();
      for (let i = 0; i < intArrays20k.length; i++) MapExt.Key.$$Array.Int.set(m, intArrays20k[i], i);
      let s = 0;
      for (let i = 0; i < intArrays20k.length; i++) s += MapExt.Key.$$Array.Int.get(m, intArrays20k[i]) ?? 0;
      return s;
    },
    retain: () => {
      const m = MapExt.Key.$$Array.Int.make();
      for (let i = 0; i < intArrays20k.length; i++) MapExt.Key.$$Array.Int.set(m, intArrays20k[i], i);
      return m;
    },
  },

  // --- Set ---
  {
    name: "Set.Value.Int union+intersection (25k)",
    fn: () =>
      SetExt.Value.Int.size(SetExt.Value.Int.union(preSetIntA, preSetIntB)) +
      SetExt.Value.Int.size(SetExt.Value.Int.intersection(preSetIntA, preSetIntB)),
  },
  {
    name: "Set.Value.Tuple2.IntInt add (50k)",
    fn: () => {
      const s = SetExt.Value.Tuple2.IntInt.make();
      for (let i = 0; i < N_MAP; i++) SetExt.Value.Tuple2.IntInt.add(s, pairs50k[i]);
      return SetExt.Value.Tuple2.IntInt.size(s);
    },
    retain: () => {
      const s = SetExt.Value.Tuple2.IntInt.make();
      for (let i = 0; i < N_MAP; i++) SetExt.Value.Tuple2.IntInt.add(s, pairs50k[i]);
      return s;
    },
  },
  {
    name: "Set.Value.Tuple2.IntInt has (50k)",
    fn: () => {
      let c = 0;
      for (let i = 0; i < N_MAP; i++) if (SetExt.Value.Tuple2.IntInt.has(preSetIntInt, pairs50k[i])) c++;
      return c;
    },
  },
  {
    name: "Set.Value.Tuple2.IntInt fromIterator (50k)",
    fn: () => SetExt.Value.Tuple2.IntInt.size(SetExt.Value.Tuple2.IntInt.fromIterator(pairs50k.values())),
  },
  {
    name: "Set.Value.Tuple2.IntInt union+intersection (25k)",
    fn: () =>
      SetExt.Value.Tuple2.IntInt.size(SetExt.Value.Tuple2.IntInt.union(preSetIntIntA, preSetIntIntB)) +
      SetExt.Value.Tuple2.IntInt.size(SetExt.Value.Tuple2.IntInt.intersection(preSetIntIntA, preSetIntIntB)),
  },

  // --- Immutable ---
  {
    name: "Immutable.Map.Key.Int set+get (50k)",
    fn: () => {
      let m = ImmMap.Key.Int.empty;
      for (let i = 0; i < N_MAP; i++) m = ImmMap.Key.Int.set(m, ints50k[i], i);
      let s = 0;
      for (let i = 0; i < N_MAP; i++) s += ImmMap.Key.Int.get(m, ints50k[i]) ?? 0;
      return s;
    },
    retain: () => {
      let m = ImmMap.Key.Int.empty;
      for (let i = 0; i < N_MAP; i++) m = ImmMap.Key.Int.set(m, ints50k[i], i);
      return m;
    },
  },
  {
    name: "Immutable.Map.Key.Tuple2.IntInt set+get (50k)",
    fn: () => {
      let m = ImmMap.Key.Tuple2.IntInt.empty;
      for (let i = 0; i < N_MAP; i++) m = ImmMap.Key.Tuple2.IntInt.set(m, pairs50k[i], i);
      let s = 0;
      for (let i = 0; i < N_MAP; i++) s += ImmMap.Key.Tuple2.IntInt.get(m, pairs50k[i]) ?? 0;
      return s;
    },
    retain: () => {
      let m = ImmMap.Key.Tuple2.IntInt.empty;
      for (let i = 0; i < N_MAP; i++) m = ImmMap.Key.Tuple2.IntInt.set(m, pairs50k[i], i);
      return m;
    },
  },
  {
    name: "Immutable.Map.Key.Int 1k snapshots (n=1k)",
    fn: () => {
      const versions = new Array(1_000);
      let m = preImmMapInt1k;
      for (let i = 0; i < 1_000; i++) {
        m = ImmMap.Key.Int.set(m, ints1k[i], i + 1_000);
        versions[i] = m;
      }
      return (
        (ImmMap.Key.Int.get(versions[0], ints1k[0]) ?? 0) +
        (ImmMap.Key.Int.get(versions[999], ints1k[999]) ?? 0) +
        versions.length
      );
    },
    retain: () => {
      const versions = new Array(1_000);
      let m = preImmMapInt1k;
      for (let i = 0; i < 1_000; i++) {
        m = ImmMap.Key.Int.set(m, ints1k[i], i + 1_000);
        versions[i] = m;
      }
      return versions;
    },
  },
  {
    name: "Immutable.Set.Value.Int union+inter+diff (25k)",
    fn: () =>
      ImmSet.Value.Int.size(ImmSet.Value.Int.union(preImmSetIntA, preImmSetIntB)) +
      ImmSet.Value.Int.size(ImmSet.Value.Int.intersection(preImmSetIntA, preImmSetIntB)) +
      ImmSet.Value.Int.size(ImmSet.Value.Int.difference(preImmSetIntA, preImmSetIntB)),
  },

  // --- End-to-End ---
  {
    name: "E2E Grid BFS 100x100 (Map+Set Tuple2.IntInt)",
    fn: runGridBFS,
  },
];

const opts = parseArgs(process.argv.slice(2));
const selected = opts.filter ? benchmarks.filter((b) => opts.filter.test(b.name)) : benchmarks;
const baseline = opts.compare ? JSON.parse(fs.readFileSync(opts.compare, "utf8")) : null;
const git = getGitInfo();

console.log(`rescript-stdlib-fp benchmark suite (${selected.length} cases, ${WARMUP} warmup, ${RUNS} GC-isolated runs)`);
console.log(`node=${process.version}  branch=${git.branch}  commit=${git.commit}`);
if (baseline) {
  console.log(`comparing against baseline: ${opts.compare} (branch=${baseline.git?.branch} commit=${baseline.git?.commit})\n`);
} else {
  console.log("");
}

const results = {};
for (const b of selected) {
  const base = baseline?.results?.[b.name];
  let checksum;
  for (let w = 0; w < WARMUP; w++) {
    const res = b.fn();
    if (typeof res !== "number" || Number.isNaN(res)) {
      throw new Error(`Invalid checksum in ${b.name}: ${res}`);
    }
    if (checksum === undefined) checksum = res;
    else if (res !== checksum) throw new Error(`Non-deterministic checksum in ${b.name}: ${res} vs ${checksum}`);
  }
  const iters = Number.isInteger(base?.iters) && base.iters > 0 ? base.iters : calibrateIters(b.fn, checksum, b.name);
  if (iters > 1) {
    for (let w = 0; w < 2; w++) {
      for (let i = 0; i < iters; i++) {
        const res = b.fn();
        if (res !== checksum) throw new Error(`Checksum mismatch in ${b.name}: ${res} vs ${checksum}`);
      }
    }
  }
  const samples = [];
  for (let r = 0; r < RUNS; r++) {
    if (global.gc) global.gc();
    const t0 = performance.now();
    for (let i = 0; i < iters; i++) {
      const res = b.fn();
      if (res !== checksum) throw new Error(`Checksum mismatch in ${b.name}: ${res} vs ${checksum}`);
    }
    samples.push((performance.now() - t0) / iters);
  }
  const st = stats(samples);
  const allocMB = measureAllocMB(b.fn);
  const retainedMB = measureRetainedMB(b.retain);
  results[b.name] = {
    ...st,
    iters,
    allocMB,
    ...(retainedMB !== null ? { retainedMB } : {}),
    checksum,
  };

  const memStr =
    allocMB !== null
      ? `alloc=${allocMB.toFixed(2).padStart(5)}MB${retainedMB !== null ? ` ret=${retainedMB.toFixed(2).padStart(4)}MB` : ""}`
      : "";
  const iterStr = iters > 1 ? ` (x${iters})` : "";

  if (base) {
    if (base.checksum !== checksum) {
      throw new Error(`Baseline checksum mismatch in ${b.name}: got ${checksum}, baseline had ${base.checksum}`);
    }
    const deltaPct =
      base.medianMs > 0
        ? `${(((base.medianMs - st.medianMs) / base.medianMs) * 100).toFixed(1)}%`
        : st.medianMs === 0
          ? "0.0%"
          : "n/a";
    const ratio =
      base.medianMs > 0 && st.medianMs > 0
        ? `${(base.medianMs / st.medianMs).toFixed(2)}x`
        : base.medianMs === 0 && st.medianMs === 0
          ? "1.00x"
          : "n/a";
    const sep = st.maxMs < base.minMs ? "FASTER" : st.minMs > base.maxMs ? "SLOWER" : "OVERLAP";
    const retDelta =
      retainedMB !== null && base.retainedMB != null
        ? ` ret:${base.retainedMB.toFixed(2)}->${retainedMB.toFixed(2)}MB`
        : "";
    const allocDelta =
      allocMB !== null && base.allocMB != null
        ? ` alloc:${base.allocMB.toFixed(2)}->${allocMB.toFixed(2)}MB`
        : "";
    console.log(
      `  ${b.name.padEnd(48)} base=${fmtMs(base.medianMs).padStart(7)}ms  now=${fmtMs(st.medianMs).padStart(7)}ms  ${deltaPct.padStart(7)} (${ratio}) [${sep.padEnd(7)}]${allocDelta}${retDelta}${iterStr}`
    );
  } else {
    console.log(
      `  ${b.name.padEnd(48)} median=${fmtMs(st.medianMs).padStart(7)}ms  [${fmtMs(st.minMs)}..${fmtMs(st.maxMs)}ms]${iterStr.padEnd(9)}  ${memStr}`
    );
  }
}

gcObserver.disconnect();

if (opts.save) {
  const payload = {
    schemaVersion: 3,
    timestamp: new Date().toISOString(),
    nodeVersion: process.version,
    warmup: WARMUP,
    runs: RUNS,
    memRuns: MEM_RUNS,
    minSampleMs: MIN_SAMPLE_MS,
    git,
    results,
  };
  fs.mkdirSync(path.dirname(path.resolve(opts.save)), { recursive: true });
  fs.writeFileSync(opts.save, JSON.stringify(payload, null, 2) + "\n");
  console.log(`\nSaved baseline to ${opts.save}`);
}
