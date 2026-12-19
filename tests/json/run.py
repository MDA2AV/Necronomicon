#!/usr/bin/env python3
"""Necronomicon's JSON, checked through njtool against HttpArena's json profile.

Uses the HttpArena checkout for the contract and its documents (no copies here):
scripts/json_bodies.py (the generator, transform() and differs()), the special
cases of scripts/validate-json.py, and JSONTestSuite in scripts/json-test-suite.

  python3 tests/json/run.py [--httparena DIR] [--njtool PATH] [--seed N]

Every n_ case must fail to parse (njtool exits 2), every y_ case within the
profile's contract must round-trip exactly, no case may crash; documents of
every shape the profile sends must come back reordered by k, value for value,
with their types.
"""
import argparse
import importlib.util
import json
import os
import random
import subprocess
import sys
import tempfile
from pathlib import Path

ap = argparse.ArgumentParser()
ap.add_argument("--httparena", default=os.environ.get("HTTPARENA", "/home/diogo/Desktop/Socket/HttpArena"))
ap.add_argument("--njtool", default=str(Path(__file__).resolve().parent / "build" / "njtool"))
ap.add_argument("--seed", type=int, default=None)
args = ap.parse_args()

scripts = Path(args.httparena) / "scripts"


def load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    saved, sys.argv = sys.argv, [str(path)]
    try:
        spec.loader.exec_module(mod)
    finally:
        sys.argv = saved
    return mod


bodies = load("json_bodies", scripts / "json_bodies.py")
vj = load("validate_json", scripts / "validate-json.py")
SUITE = scripts / "json-test-suite" / "test_parsing"

PASS = FAIL = 0
TMP = Path(tempfile.mkdtemp(prefix="njtool-"))


def result(label, ok, detail=""):
    global PASS, FAIL
    if ok:
        PASS += 1
        print(f"  PASS [{label}]{' (' + detail + ')' if detail else ''}")
    else:
        FAIL += 1
        print(f"  FAIL [{label}]{': ' + detail if detail else ''}")


def run(body: bytes, k=None):
    """njtool on body: (exit status, stdout)."""
    f = TMP / "doc.json"
    f.write_bytes(body)
    cmd = [args.njtool, str(f)] + ([str(k)] if k is not None else [])
    p = subprocess.run(cmd, capture_output=True, timeout=60)
    return p.returncode, p.stdout


def answer(doc, body, k):
    """None, or what is wrong with njtool's answer to body under k."""
    code, out = run(body, k)
    if code != 0:
        return f"exit {code}: {out[:120]!r}"
    try:
        got = bodies.parse(out)
    except ValueError as e:
        return f"output is not JSON ({e}): {out[:160]!r}"
    d = bodies.differs(got, bodies.transform(doc, k))
    return f"{d} (k={k})" if d else None


def round_trip(label, doc, rng, text=None, k=None, ascii=None):
    body = text if text is not None else bodies.encode(doc, ascii=bool(ascii))
    if k is None:
        k = rng.randint(0, vj.K_MAX)
    problem = answer(doc, body, k)
    result(label, problem is None, problem or f"{len(body):,} bytes, k={k}")
    return problem is None


def main():
    seed = args.seed if args.seed is not None else random.SystemRandom().randrange(1 << 32)
    rng = random.Random(seed)
    print(f"  [info] seed {seed}")

    # ── JSONTestSuite ──
    for prefix in ("n_", "y_", "i_"):
        files = sorted(SUITE.glob(prefix + "*.json"))
        bad, exact, other = [], 0, 0
        for f in files:
            raw = f.read_bytes()
            code, out = run(raw, 1)
            if code not in (0, 2):
                bad.append(f"{f.name}: exit {code}")
                continue
            if prefix == "n_" and code != 2:
                bad.append(f"{f.name}: parsed, expected an error: {out[:60]!r}")
            elif prefix == "y_":
                doc = vj.in_contract(raw)
                if doc is not None:
                    exact += 1
                    if code != 0:
                        bad.append(f"{f.name}: refused: {out[:60]!r}")
                    else:
                        try:
                            d = bodies.differs(bodies.parse(out), bodies.transform(doc, 1))
                        except ValueError as e:
                            d = f"not JSON ({e}): {out[:80]!r}"
                        if d:
                            bad.append(f"{f.name}: {d}")
                else:
                    other += 1
        detail = {"n_": f"all {len(files)} refused",
                  "y_": f"{exact} within the contract round-tripped, {other} others without harm",
                  "i_": f"{len(files)} survived"}[prefix]
        result(f"JSONTestSuite {prefix}", not bad, "; ".join(bad[:4]) + (f" (+{len(bad) - 4})" if len(bad) > 4 else "") if bad else detail)

    # ── documents drawn on the spot, like validate-json.py's ──
    plans = [dict(records=1), dict(size=rng.randint(2_000, 6_000)), dict(size=rng.randint(6_000, 24_000)),
             dict(size=rng.randint(24_000, 96_000)), dict(size=rng.randint(96_000, 256_000))]
    for n in range(20):
        ascii = n % 2 == 1
        doc = bodies.document(rng, style=bodies.STYLES[n % len(bodies.STYLES)], ascii=ascii, **plans[n % len(plans)])
        doc = vj.shuffled(doc, rng)
        text = json.dumps(doc, ensure_ascii=ascii, separators=(",", ":")).encode()
        round_trip(f"drawn document {n + 1} ({'\\u' if ascii else 'utf-8'})", doc, rng, text=text)

    # ── the benchmark's own bodies ──
    ok = 0
    picks = rng.sample(range(bodies.CORPUS_SIZE), 48)
    for i in picks:
        k, doc, body = bodies.split(bodies.fill(bodies.request(i), rng))
        problem = answer(doc, body, k)
        if problem:
            result(f"corpus request {i:04d}", False, problem)
        else:
            ok += 1
    result("corpus requests", ok == len(picks), f"{ok} of {len(picks)} round-tripped")

    # ── validate-json.py's special cases ──
    doc = {"lengths": [list(range(n)) for n in range(10)],
           "nested": [[1, [2, 3, [4, 5, 6]], 7], [], [[[]]], [{"in": [8, 9]}, {"in": []}]],
           "objects": [{"a": [1, 2]}, {"b": [3]}, {"c": [4, 5, 6, 7]}],
           "mixed": [None, True, 1, "1", 1.5, {}, [], {"x": [None, False]}]}
    for k in (0, 1, 2, 3, 5, 7, 2520, 999_999_937, vj.K_MAX):
        round_trip(f"arrays by k={k}", doc, rng, k=k)
    root = bodies.document(rng, records=2, style="array") + [7, -3, "7", None, True, False, 2.5, [], {}, [1, [2, [3, "4"]]], {"n": 5}]
    round_trip("root array", root, rng)
    round_trip("empty object", {}, rng)
    round_trip("empty array", [], rng)
    kinds = [1, "1", 1.5, True, False, None, {}, [], {"w": 2}, [3, "3", None, 4.25], "", 0, -12]
    round_trip("any value anywhere", {"rows": [{"v": v, "row": i} for i, v in enumerate(kinds)],
                                      "strings": {"int": "42", "fraction": "3.5", "exponent": "1e5", "hex": "0x1F"},
                                      "empty": {"object": {}, "array": [], "in_array": [{}, [], [[]], [{}]]},
                                      "mixed": [None, True, 0, "0", 0.5, [None], {"x": None}, [[], {}]]}, rng)
    obj = {key: rng.randint(1, 1000) for key in vj.KEY_CASES}
    obj["k" * 1000] = 1
    keys = {"keys": obj, "sequential": {"0": "zero", "1": 1, "2": [2]}, "nested": {"Name": {"name": 1}, "name": [{"NAME": 2}]}}
    for ascii in (False, True):
        round_trip(f"keys ({'\\u' if ascii else 'utf-8'})", keys, rng, ascii=ascii)
    round_trip("integers", {"values": vj.INTEGERS, "named": {f"i{i}": v for i, v in enumerate(vj.INTEGERS)},
                            "nested": [[bodies.SAFE_INT], {"x": -bodies.SAFE_INT}]}, rng)
    floats = {"values": vj.FLOATS, "named": {f"f{i}": v for i, v in enumerate(vj.FLOATS)},
              "drawn": [bodies.number(rng, s) for s in bodies.FLOAT_STYLES for _ in range(40)]}
    text = (json.dumps(floats, separators=(",", ":"))[:-1] + ',"exponents":[2.5E-3,-1.5e-7,7.5e-1,1.255E+2]}').encode()
    round_trip("fractions", dict(floats, exponents=[0.0025, -1.5e-07, 0.75, 125.5]), rng, text=text)
    strings = {"values": vj.HARD_STRINGS, "named": {f"s{i}": s for i, s in enumerate(vj.HARD_STRINGS)},
               "long": "x" * 60_000 + "é" * 20_000 + "🚀" * 20_000}
    for ascii in (False, True):
        round_trip(f"strings ({'\\u' if ascii else 'utf-8'})", strings, rng, ascii=ascii)
    text = b'{"\\u0043ity":"\\u0041rena","list":["\\u0041\\u0042\\u0043",{"\\u0041":"\\u0043opy"}],"n":3}'
    code, out = run(text, 4)
    decoded = code == 0 and bodies.differs(bodies.parse(out), bodies.transform({"City": "Arena", "list": ["ABC", {"A": "Copy"}], "n": 3}, 4)) is None and b"\\u00" not in out
    result("escapes decoded", decoded, out[:100].decode(errors="replace") if not decoded else "")

    def level(d):
        if d == bodies.MAX_DEPTH:
            return 7
        return {"depth": d, "f": 0.5, "next": level(d + 1)} if d % 2 == 0 else [d, 0.25, level(d + 1)]
    round_trip("nesting", level(0), rng)
    round_trip("wide and long", {"wide": {f"k{i:04d}": i for i in range(2000)},
                                 "long": [rng.randint(-1000, 1000) for _ in range(20000)]}, rng)
    doc = vj.shuffled(bodies.document(rng, records=5), rng)
    text = json.dumps(doc, ensure_ascii=False, indent="\t", separators=(" ,", " : "))
    round_trip("formatting", doc, rng, text=("\r\n \t" + text.replace("\n", "\r\n") + " \t\r\n").encode())
    round_trip("1 MiB", bodies.document(rng, size=vj.CEILING), rng)
    text = bodies.encode(bodies.document(rng, records=4))
    for what, body in (("cut in half", text[: len(text) // 2]), ("] closing {", b'{"a":[1,2}'),
                       ("empty", b""), ("only space", b"  \r\n"), ("trailing comma", b"[1,2,]"),
                       ("two values", b"[1] [2]"), ("lone surrogate", b'["\\ud800"]'), ("raw tab", b'["a\tb"]')):
        code, out = run(body, 1)
        result(f"malformed: {what}", code == 2, f"exit {code}: {out[:60]!r}" if code != 2 else out.decode().strip())

    # ── numbers past what an integer holds, written back as the same double ──
    for text, want in ((b"[3.14159265358979323846264338327950288]", [3.141592653589793]),
                       (b"[12345678901234567890.5]", [12345678901234567890.5]),
                       (b"[0.000000000000000000000012345678901234567890123]", [1.2345678901234568e-23])):
        code, out = run(text, 0)
        ok = code == 0 and bodies.differs(bodies.parse(out), want) is None
        result(f"long mantissa {text[:24].decode()}...", ok, f"exit {code}: {out[:80]!r}")

    print(f"  json: {PASS} passed, {FAIL} failed")
    return 1 if FAIL else 0


if __name__ == "__main__":
    sys.exit(main())
