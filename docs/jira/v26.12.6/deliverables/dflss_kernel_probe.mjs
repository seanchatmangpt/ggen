#!/usr/bin/env node
// dflss_kernel_probe.mjs - calls the real fmam wafer (dist/fmam.wasm) for the DFLSS kernel ops the
// 2027 exploit-phase deliverables (13-16) depend on.
//
// Chicago: the ONLY collaborator is the wafer binary loaded through fmam's own host. No fixtures,
// no cached results, no re-implementation of the arithmetic in JS. Prints ONE JSON document on
// stdout. A wafer refusal is a RESULT (recorded with its status), not an error; the only non-zero
// exits are a missing host/wafer (2) or a load failure (3).
//
// Usage: node dflss_kernel_probe.mjs            (FMAM_ROOT env overrides /Users/sac/fmam)
import { readFileSync, existsSync, statSync } from "node:fs";
import { createHash } from "node:crypto";
import { dirname, join } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const HERE = dirname(fileURLToPath(import.meta.url));
const FMAM_ROOT = process.env.FMAM_ROOT || "/Users/sac/fmam";
const hostPath = join(FMAM_ROOT, "hosts", "js", "fmam_host.mjs");
const wasmPath = join(FMAM_ROOT, "dist", "fmam.wasm");
if (!existsSync(hostPath)) { console.error(`REFUSED HOST_MISSING: ${hostPath}`); process.exit(2); }
if (!existsSync(wasmPath)) { console.error(`REFUSED WAFER_MISSING: ${wasmPath}`); process.exit(2); }

const { FmamWafer } = await import(pathToFileURL(hostPath).href);
const enc = new TextEncoder();
const dec = new TextDecoder();
const hex = (u8) => Buffer.from(u8).toString("hex");

let w;
try {
  w = await FmamWafer.load(wasmPath);
} catch (e) {
  console.error(`REFUSED WAFER_LOAD_FAILED: ${String(e)}`);
  process.exit(3);
}

function call(op, obj) {
  const bytes = enc.encode(JSON.stringify(obj));
  const t0 = performance.now();
  const base = { op: "0x" + op.toString(16).padStart(4, "0"), inputBytes: bytes.length };
  try {
    const r = w.call(op, bytes);
    const ms = performance.now() - t0;
    const text = dec.decode(r.payload);
    let result = null;
    try { result = JSON.parse(text); } catch { /* non-JSON payload kept as text */ }
    return {
      ...base,
      status: r.status,
      statusHex: "0x" + r.status.toString(16),
      receiptBlake3: hex(r.receiptBlake3),
      payloadBytes: r.payload.length,
      ms: Number(ms.toFixed(3)),
      result,
      text: result === null ? text.slice(0, 800) : undefined,
    };
  } catch (e) {
    return { ...base, threw: String(e) };
  }
}

const hoq = JSON.parse(readFileSync(join(HERE, "dflss_hoq_input.json"), "utf8"));
const joints = ["J-01", "J-02", "J-03", "J-04", "J-05", "J-06", "J-07"].map((name) => ({ name, essential: true }));
const badRel = hoq.relationships.map((row, i) => row.map((v, j) => (i === 0 && j === 0 ? 5 : v)));

const out = {
  wafer: {
    path: wasmPath,
    bytes: statSync(wasmPath).size,
    sha256: createHash("sha256").update(readFileSync(wasmPath)).digest("hex"),
  },
  hoq: call(0x0415, hoq),
  doe: call(0x0432, { k: 7, generators: ["E=ABC", "F=BCD", "G=ACD"], foldover: true }),
  taguchi_l16: call(0x043A, { array: "L16" }),
  dfa_no_assembly_time: call(0x0438, { dfa: { parts: joints } }),
  // Positive controls: each of these MUST be refused, or the kernel is not an oracle.
  negative: {
    hoq_relationship_5: call(0x0415, { ...hoq, relationships: badRel }),
    doe_dependent_generators: call(0x0432, { k: 7, generators: ["E=ABC", "F=BCD", "G=ABE"] }),
  },
};

if (typeof w.dispose === "function") w.dispose();
process.stdout.write(JSON.stringify(out, null, 1) + "\n");
