#!/usr/bin/env python3
"""Independent verifier for the portable URL cases. Standard library only.

    verify.py --check-data
    verify.py [SELECT] [--known-gap ID]... --adapter COMMAND...
    verify.py --self-test

SELECT: any of --family NAME, --profile NAME, --case ID (each repeatable).
--adapter takes the rest of the command line. The adapter reads one JSON
request per line on stdin and writes one JSON response per line on stdout, in
request order. It is given requests only, never an expectation. A case with a
`reparse` expectation is run twice: the second request carries the
serialization the adapter returned in the first; its ID, and so its name for
--known-gap, is the case's with `/reparse` added.

Exit 0: every check of the selected cases passed, or is a declared gap.
Exit 1: a value or outcome differs, or an undeclared gap.
Exit 2: bad data, an empty selection, or a response stream that breaks the
protocol. No value is compared then, because no answer can be trusted to
belong to its request.

The R verifier (tests/testthat/helper-spec-suite.R) applies the same rules.
spec/faults.json lists what both must refuse, and each runs all of it.
"""

import argparse
import json
import os
import re
import shlex
import shutil
import subprocess
import sys
import tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
CANNED = os.path.join(ROOT, "runner", "canned_adapter.py")
REPARSE = "/reparse"
GAPS = ("unsupported", "unrepresentable")


class SpecError(Exception):
    """Bad data, bad usage or a broken response stream: exit 2."""


# --- strict JSON and the JSON Schema subset the schemas use ------------------


def no_duplicate_keys(pairs):
    out = {}
    for key, value in pairs:
        if key in out:
            raise ValueError("duplicate key %r" % key)
        out[key] = value
    return out


def no_constant(name):
    raise ValueError("%s is not JSON" % name)


def parse_json(text):
    """TEXT's value, or ValueError. Text that UTF-8 cannot hold (a lone
    surrogate) and nesting too deep to read are errors like any other."""
    try:
        value = json.loads(text, object_pairs_hook=no_duplicate_keys,
                           parse_constant=no_constant)
        json.dumps(value, ensure_ascii=False).encode("utf-8")
    except UnicodeEncodeError:
        raise ValueError("a lone surrogate is not text")
    except RecursionError:
        raise ValueError("nested too deeply")
    return value


TYPES = {"object": dict, "string": str, "null": type(None)}
ANNOTATIONS = {"$schema", "title", "description"}


def schema_errors(value, schema, where="$"):
    """Errors of VALUE against SCHEMA. An unknown keyword is itself an error:
    a rule this subset cannot check must not read as satisfied."""
    errors = []
    for key, rule in schema.items():
        if key in ANNOTATIONS:
            continue
        if key == "type":
            names = rule if isinstance(rule, list) else [rule]
            if not any(isinstance(value, TYPES[n]) for n in names):
                return ["%s: expected %s" % (where, " or ".join(names))]
        elif key == "const":
            if type(value) is not type(rule) or value != rule:
                errors.append("%s: expected %r" % (where, rule))
        elif key == "enum":
            if value not in rule:
                errors.append("%s: %r is not one of %r" % (where, value, rule))
        elif key == "pattern":
            if not re.search(rule[:-1] + r"\Z" if rule.endswith("$") else rule, value):
                errors.append("%s: %r does not match %s" % (where, value, rule))
        elif key == "minLength":
            if len(value) < rule:
                errors.append("%s: too short" % where)
        elif key == "minProperties":
            if len(value) < rule:
                errors.append("%s: too few members" % where)
        elif key == "required":
            errors += ["%s: missing %s" % (where, k) for k in rule if k not in value]
        elif key == "properties":
            for name, sub in rule.items():
                if name in value:
                    errors += schema_errors(value[name], sub, "%s.%s" % (where, name))
        elif key == "additionalProperties":
            for name in value:
                if name in schema.get("properties", {}):
                    continue
                if rule is False:
                    errors.append("%s: unexpected member %s" % (where, name))
                else:
                    errors += schema_errors(value[name], rule, "%s.%s" % (where, name))
        else:
            errors.append("%s: schema keyword %s is not implemented" % (where, key))
    return errors


# --- the suite ---------------------------------------------------------------


def read(path):
    with open(path, encoding="utf-8", newline="") as fh:
        return fh.read()


def load_suite(root=ROOT):
    """The suite, or SpecError listing everything wrong with it."""
    try:
        return read_suite(root)
    except (KeyError, TypeError, AttributeError) as exc:
        raise SpecError("a suite file lacks a member: %r" % exc)
    except OSError as exc:
        raise SpecError("the suite cannot be read: %s" % exc)


def read_suite(root):
    errors = []

    def load(rel, parse=parse_json):
        try:
            return parse(read(os.path.join(root, rel)))
        except (OSError, ValueError) as exc:
            raise SpecError("%s: %s" % (rel, exc))

    suite = load("suite.json")
    profiles = load("profiles.json")
    schemas = {n: load("schema/%s.schema.json" % n) for n in ("request", "response", "case")}
    for name in ("request", "response"):
        if schemas[name]["properties"]["wire"]["const"] != suite["wire_version"]:
            errors.append("%s schema and suite.json disagree on the wire version" % name)
    for name, prof in profiles.items():
        if prof["standard"] not in suite["sources"]:
            errors.append("profile %s: unknown standard" % name)
        target = prof.get("reparse")
        if target is not None and (target not in profiles or "serialized" not in prof["fields"]
                                   or profiles[target]["operation"] == "resolve"):
            errors.append("profile %s: cannot reparse through %s" % (name, target))
    errors += ["source %s: no url" % n for n, s in suite["sources"].items() if "url" not in s]
    if errors:
        raise SpecError("\n".join(errors))

    base = os.path.join(root, "families")
    names = sorted(n for n in os.listdir(base) if os.path.isdir(os.path.join(base, n)))
    families, rules, cases, used = [], {}, [], set()
    for name in names:
        family = load("families/%s/family.json" % name)
        families.append(family)
        if family["family"] != name:
            errors.append("%s: family.json names %s" % (name, family["family"]))
        own = {rule["id"]: rule for rule in family["rules"]}
        for rule in family["rules"]:
            if rule["id"] in rules:
                errors.append("rule %s: duplicate" % rule["id"])
            rules[rule["id"]] = rule
            clauses = rule["clauses"]
            if (not clauses or not set(clauses) <= set(suite["sources"])
                    or not all(a and isinstance(a, list) for a in clauses.values())):
                errors.append("rule %s: bad clause source" % rule["id"])
        rel = "families/%s/cases.jsonl" % name
        lines = load(rel, lambda text: text.split("\n"))
        if lines[-1] == "":
            lines.pop()
        for number, line in enumerate(lines, 1):
            where = "%s:%d" % (rel, number)
            try:
                case = parse_json(line)
            except ValueError as exc:
                errors.append("%s: %s" % (where, exc))
                continue
            bad = schema_errors(case, schemas["case"])
            errors += ["%s: %s" % (where, e) for e in bad]
            if not bad:
                errors += ["%s: %s" % (where, e) for e in case_errors(case, own, profiles)]
                cases.append(dict(case, family=name))
                used.add(case["rule"])
    ids = [c["id"] for c in cases]
    errors += ["case %s: duplicate" % i for i in sorted(set(i for i in ids if ids.count(i) > 1))]
    errors += ["rule %s: no case exercises it" % r for r in rules if r not in used]
    if not cases:
        errors.append("the suite holds no case")
    if errors:
        raise SpecError("\n".join(errors))
    return {"wire": suite["wire_version"], "sources": suite["sources"], "profiles": profiles,
            "schemas": schemas, "families": families, "rules": rules, "cases": cases}


def case_errors(case, rules, profiles):
    """Errors of CASE against its own family's RULES."""
    prof = profiles.get(case["profile"])
    if prof is None:
        return ["unknown profile %s" % case["profile"]]
    rule = rules.get(case["rule"])
    if rule is None:
        return ["unknown rule %s" % case["rule"]]
    out = []
    if prof["operation"] == "resolve" and "base" not in case["input"]:
        out.append("input.base is required for resolve")
    if prof["operation"] != "resolve" and "base" in case["input"]:
        out.append("input.base is only for resolve")
    if prof["standard"] not in rule["clauses"]:
        out.append("rule %s cites no %s clause" % (case["rule"], prof["standard"]))
    out += expect_errors(case["expect"], prof, "expect")
    if "reparse" in case:
        if "reparse" not in prof or case["expect"]["outcome"] != "success":
            out.append("reparse needs a successful serialize case")
        else:
            out += expect_errors(case["reparse"], profiles[prof["reparse"]], "reparse")
    return out


def expect_errors(expect, prof, where):
    fields = expect.get("fields")
    if (expect["outcome"] == "success") != bool(fields):
        return ["%s: success needs fields, and nothing else may have them" % where]
    return ["%s: %s is not a field of the profile" % (where, f)
            for f in (fields or {}) if f not in prof["fields"]]


def select(cases, family=None, profile=None, case=None):
    everything = cases
    for flag, wanted, key in (("--family", family, "family"), ("--profile", profile, "profile"),
                              ("--case", case, "id")):
        if wanted:
            unknown = sorted(set(wanted) - {c[key] for c in everything})
            if unknown:
                raise SpecError("%s: no case has %s" % (flag, ", ".join(unknown)))
            cases = [c for c in cases if c[key] in wanted]
    if not cases:
        raise SpecError("the selection is empty")
    return cases


# --- one exchange ------------------------------------------------------------


def command_adapter(command):
    """COMMAND as a function from the request bytes to the response bytes."""
    def adapter(data):
        try:
            run = subprocess.run(command, input=data, stdout=subprocess.PIPE, timeout=300, check=False)
        except (OSError, subprocess.TimeoutExpired) as exc:
            raise SpecError("adapter: %s" % exc)
        if run.returncode != 0:
            raise SpecError("adapter exited with status %d" % run.returncode)
        return run.stdout
    return adapter


def exchange(suite, requests, adapter):
    """{id: response} for REQUESTS, or SpecError for any protocol fault."""
    for req in requests:
        bad = schema_errors(req, suite["schemas"]["request"])
        if bad:
            raise SpecError("request %s: %s" % (req["id"], "; ".join(bad)))
    text = "".join(json.dumps(r, ensure_ascii=True) + "\n" for r in requests)
    return read_responses(suite, requests, adapter(text.encode("ascii")))


def read_responses(suite, requests, raw):
    try:
        lines = raw.decode("utf-8").split("\n")
    except UnicodeDecodeError as exc:
        raise SpecError("malformed response stream: %s" % exc)
    if lines.pop() != "":
        raise SpecError("malformed response stream: the last line has no newline")
    faults, seen = [], []
    by_id = {r["id"]: r for r in requests}
    out = {}
    for number, line in enumerate(lines, 1):
        try:
            res = parse_json(line)
        except ValueError as exc:
            faults.append("malformed response on line %d: %s" % (number, exc))
            continue
        bad = schema_errors(res, suite["schemas"]["response"])
        if bad:
            faults.append("malformed response on line %d: %s" % (number, "; ".join(bad)))
            continue
        rid = res["id"]
        if rid not in by_id:
            faults.append("extra response %s" % rid)
            continue
        if rid in out:
            faults.append("duplicate response %s" % rid)
            continue
        if (res["outcome"] == "success") != ("observed" in res):
            faults.append("malformed response %s: observed goes with success only" % rid)
        fields = suite["profiles"][by_id[rid]["profile"]]["fields"]
        faults += ["malformed response %s: %s is not a field of the profile" % (rid, f)
                   for f in res.get("observed", {}) if f not in fields]
        out[rid] = res
        seen.append(rid)
    missing = [r["id"] for r in requests if r["id"] not in out]
    faults += ["missing response %s" % m for m in missing]
    if not faults and seen != [r["id"] for r in requests]:
        faults.append("reordered responses: they must follow request order")
    if faults:
        raise SpecError("\n".join(faults))
    return out


def compare(expect, response):
    """[(field, expected, actual)] as display strings; empty means it passed."""
    if response["outcome"] != expect["outcome"]:
        return [("outcome", expect["outcome"], response["outcome"])]
    diffs = []
    for field, want in expect.get("fields", {}).items():
        observed = response["observed"]
        if field not in observed:
            diffs.append((field, json.dumps(want), "(field not observed)"))
        elif observed[field] != want:
            diffs.append((field, json.dumps(want), json.dumps(observed[field])))
    return diffs


def clause_urls(suite, case):
    standard = suite["profiles"][case["profile"]]["standard"]
    base = suite["sources"][standard]["url"]
    return ["%s#%s" % (base, a) for a in suite["rules"][case["rule"]]["clauses"][standard]]


def verify(suite, cases, adapter, known_gaps=()):
    """(failures, gaps, passed). A failure is (case, stage, input, diffs)."""
    checks = {c["id"] for c in suite["cases"]} | {c["id"] + REPARSE for c in suite["cases"] if "reparse" in c}
    unknown = sorted(set(known_gaps) - checks)
    if unknown:
        raise SpecError("--known-gap: no such case: %s" % ", ".join(unknown))
    failures, gaps, passed, again = [], [], [], []

    def request(rid, profile, inputs):
        return {"wire": suite["wire"], "id": rid, "profile": profile, "input": inputs}

    def judge(case, stage, text, expect, res):
        name = check_id(case, stage)
        if res["outcome"] in GAPS and name in known_gaps:
            gaps.append((name, res["outcome"]))
            return
        diffs = compare(expect, res)
        if name in known_gaps:
            diffs.append(("outcome", "the declared gap", res["outcome"]))
        if diffs:
            failures.append((case, stage, text, diffs))
        else:
            passed.append(name)

    first = exchange(suite, [request(c["id"], c["profile"], c["input"]) for c in cases], adapter)
    for case in cases:
        res = first[case["id"]]
        judge(case, "case", case["input"]["url"], case["expect"], res)
        if "reparse" in case and res["outcome"] not in GAPS:
            text = res.get("observed", {}).get("serialized")
            if text is None:
                failures.append((case, "reparse", case["input"]["url"],
                                 [("serialized", "a string to reparse", "none")]))
            else:
                again.append((case, text))
    if again:
        second = exchange(suite, [request(c["id"] + REPARSE, suite["profiles"][c["profile"]]["reparse"], {"url": t})
                                  for c, t in again], adapter)
        for case, text in again:
            judge(case, "reparse", text, case["reparse"], second[case["id"] + REPARSE])
    failures.sort(key=lambda f: (len(f[2]), f[0]["id"], f[1]))
    return failures, gaps, passed


def check_id(case, stage):
    return case["id"] + (REPARSE if stage == "reparse" else "")


def report(suite, cases, result, command, known_gaps):
    failures, gaps, passed = result
    for case, stage, url, diffs in failures:
        print("FAIL %s (%s)" % (case["id"], stage))
        print("  input    %s" % json.dumps(url))
        if "base" in case["input"]:
            print("  base     %s" % json.dumps(case["input"]["base"]))
        for field, want, got in diffs:
            print("  %s: expected %s, observed %s" % (field, want, got))
        print("  clause   %s" % " ".join(clause_urls(suite, case)))
        # Both paths are as they were typed, so this runs where the run did.
        rerun = [sys.executable, sys.argv[0], "--case", case["id"]]
        for name in known_gaps:
            if name in (case["id"], case["id"] + REPARSE):
                rerun += ["--known-gap", name]
        print("  rerun    %s" % " ".join(shlex.quote(a) for a in rerun + ["--adapter"] + command))
    for name, outcome in gaps:
        print("GAP  %s: %s (not a pass)" % (name, outcome))
    print("%d case(s) selected: %d check(s) passed, %d failed, %d gap(s)"
          % (len(cases), len(passed), len(failures), len(gaps)))
    print("Evidence is bounded by the selected cases and the pinned revisions.")


# --- self-test ---------------------------------------------------------------


def fault_result(sample, fault):
    """What this verifier makes of the sample suite and its canned answers
    once FAULT has damaged one of the files. The format is in spec/README.md."""
    texts = {name: "".join(line + "\n" for line in lines) for name, lines in sample.items()}
    name = fault.get("file")
    if name is not None:
        before = texts[name] if name in texts else read(os.path.join(ROOT, name))
        new = fault["new"] * int(fault.get("times", "1"))
        texts[name] = before.replace(fault["old"], new, 1) if "old" in fault else new
        if texts[name] == before:
            return "the edit changed nothing"
    answers = [texts.pop("first"), texts.pop("second")]
    with tempfile.TemporaryDirectory() as tmp:
        shutil.copytree(os.path.join(ROOT, "schema"), os.path.join(tmp, "schema"))
        for rel in ("suite.json", "profiles.json"):
            shutil.copy(os.path.join(ROOT, rel), tmp)
        os.makedirs(os.path.join(tmp, "families", "sample"))
        for rel, text in texts.items():
            with open(os.path.join(tmp, rel), "w", encoding="utf-8", newline="") as fh:
                fh.write(text)
        try:
            suite = load_suite(tmp)
            failures, gaps, passed = verify(suite, suite["cases"], lambda _: answers.pop(0).encode("utf-8"),
                                            fault.get("known_gaps", []))
        except SpecError as exc:
            return {"refused": str(exc)}
    return {"fails": sorted(check_id(f[0], f[1]) for f in failures),
            "gaps": sorted(g[0] for g in gaps), "passes": sorted(passed)}


def fault_problem(sample, fault):
    got = fault_result(sample, fault)
    if "refused" in fault:
        ok = "refused" in got and fault["refused"] in got["refused"]
    else:
        ok = got == {k: sorted(fault.get(k, [])) for k in ("fails", "gaps", "passes")}
    return None if ok else "%s: %s" % (fault["why"], got)


def self_test():
    problems = []

    def note(label, problem):
        print("%s %s" % ("FAIL" if problem else "ok  ", label))
        if problem:
            problems.append(problem)

    def run(label, args, code, text, absent=None):
        got = subprocess.run([sys.executable, "-B", os.path.abspath(__file__)] + args,
                             stdout=subprocess.PIPE, stderr=subprocess.STDOUT, check=False)
        out = got.stdout.decode("utf-8")
        ok = got.returncode == code and text in out and (absent is None or absent not in out)
        note(label, None if ok else "%s: exit %d, wanted %d with %r\n%s" % (label, got.returncode, code, text, out))
        return out

    shared = parse_json(read(os.path.join(ROOT, "faults.json")))
    for fault in shared["faults"]:
        note("shared: " + fault["why"], fault_problem(shared["sample"], fault))

    # The rest is the command line and the byte stream, which R does not have.
    canned = ["--adapter", sys.executable, "-B", CANNED, "--fault"]
    run("a correct adapter -> exit 0", canned + ["none"], 0, " 0 failed, 0 gap(s)")
    run("no answer at all -> exit 2", canned + ["silent"], 2, "missing response")
    run("an adapter that crashes -> exit 2", canned + ["crash"], 2, "adapter exited with status 3")
    run("no such adapter -> exit 2", ["--adapter", os.path.join(ROOT, "no-such-file")], 2, "ERROR adapter: ")
    run("no final newline -> exit 2", canned + ["no-newline"], 2, "the last line has no newline")
    run("bytes that are not UTF-8 -> exit 2", canned + ["not-utf8"], 2, "malformed response stream")
    run("no adapter named -> exit 2", [], 2, "name an adapter command")
    run("empty selection -> exit 2",
        ["--profile", "rfc3986.source", "--case", "presence.whatwg.general.absent"] + canned + ["none"],
        2, "the selection is empty")
    run("unknown selector -> exit 2", ["--case", "no.such.case"] + canned + ["none"], 2, "no case has")
    # The collapse is caught although every serialization is still right.
    out = run("collapsed empties, serialize cases alone: only the reparse fails -> exit 1",
              ["--profile", "whatwg.serialize"] + canned + ["collapse-empty"], 1, "(reparse)", absent="(case)")
    rerun = [line.split(None, 1)[1] for line in out.splitlines() if line.startswith("  rerun ")]
    again = subprocess.run(shlex.split(rerun[0]) if rerun else ["false"], stdout=subprocess.PIPE, check=False)
    note("the printed rerun command repeats the failure",
         None if again.returncode == 1 and b"1 case(s) selected" in again.stdout else "rerun: %r" % rerun[:1])
    if problems:
        print("\n".join(problems))
        print("self-test: FAIL")
        return 1
    print("self-test: PASS")
    return 0


def main(argv):
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--check-data", action="store_true")
    parser.add_argument("--self-test", action="store_true")
    parser.add_argument("--family", action="append")
    parser.add_argument("--profile", action="append")
    parser.add_argument("--case", action="append")
    parser.add_argument("--known-gap", action="append", default=[])
    parser.add_argument("--adapter", nargs=argparse.REMAINDER)
    args = parser.parse_args(argv)
    try:
        suite = load_suite()
        if args.self_test:
            return self_test()
        if args.check_data:
            print("data ok: %d family(ies), %d rule(s), %d case(s), wire version %d"
                  % (len(suite["families"]), len(suite["rules"]), len(suite["cases"]), suite["wire"]))
            return 0
        if not args.adapter:
            raise SpecError("name an adapter command, --check-data or --self-test")
        cases = select(suite["cases"], args.family, args.profile, args.case)
        result = verify(suite, cases, command_adapter(args.adapter), args.known_gap)
        report(suite, cases, result, args.adapter, args.known_gap)
        return 1 if result[0] else 0
    except SpecError as exc:
        print("ERROR %s" % exc)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
