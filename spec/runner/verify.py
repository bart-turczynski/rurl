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
serialization the adapter returned in the first.

Exit 0: every selected case passed, or is a declared gap the adapter reported.
Exit 1: a value or outcome differs, or an undeclared gap.
Exit 2: bad data, an empty selection, or a response stream that breaks the
protocol. No value is compared then, because no answer can be trusted to
belong to its request.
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
    return json.loads(text, object_pairs_hook=no_duplicate_keys,
                      parse_constant=no_constant)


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
    errors = []

    def load(rel):
        try:
            return parse_json(read(os.path.join(root, rel)))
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
        if target is not None and (target not in profiles or "serialized" not in prof["fields"]):
            errors.append("profile %s: cannot reparse through %s" % (name, target))

    base = os.path.join(root, "families")
    names = sorted(n for n in os.listdir(base) if os.path.isdir(os.path.join(base, n)))
    families, rules, cases = [], {}, []
    for name in names:
        family = load("families/%s/family.json" % name)
        families.append(family)
        if family["family"] != name:
            errors.append("%s: family.json names %s" % (name, family["family"]))
        for rule in family["rules"]:
            if rule["id"] in rules:
                errors.append("rule %s: duplicate" % rule["id"])
            rules[rule["id"]] = dict(rule, family=name)
            if not set(rule["clauses"]) <= set(suite["sources"]) or not all(rule["clauses"].values()):
                errors.append("rule %s: bad clause source" % rule["id"])
        rel = "families/%s/cases.jsonl" % name
        for number, line in enumerate(read(os.path.join(root, rel)).split("\n")[:-1], 1):
            where = "%s:%d" % (rel, number)
            try:
                case = parse_json(line)
            except ValueError as exc:
                errors.append("%s: %s" % (where, exc))
                continue
            bad = schema_errors(case, schemas["case"])
            errors += ["%s: %s" % (where, e) for e in bad]
            if not bad:
                errors += ["%s: %s" % (where, e) for e in case_errors(case, name, rules, profiles)]
                cases.append(dict(case, family=name))
    ids = [c["id"] for c in cases]
    errors += ["case %s: duplicate" % i for i in sorted(set(i for i in ids if ids.count(i) > 1))]
    used = {c.get("rule") for c in cases}
    errors += ["rule %s: no case exercises it" % r for r in rules if r not in used]
    if not cases:
        errors.append("the suite holds no case")
    if errors:
        raise SpecError("\n".join(errors))
    return {"wire": suite["wire_version"], "sources": suite["sources"], "profiles": profiles,
            "schemas": schemas, "families": families, "rules": rules, "cases": cases}


def case_errors(case, family, rules, profiles):
    prof = profiles.get(case["profile"])
    if prof is None:
        return ["unknown profile %s" % case["profile"]]
    rule = rules.get(case["rule"])
    if rule is None or rule["family"] != family:
        return ["unknown rule %s" % case["rule"]]
    out = []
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


def exchange(suite, requests, command):
    """{id: response} for REQUESTS, or SpecError for any protocol fault."""
    for req in requests:
        bad = schema_errors(req, suite["schemas"]["request"])
        if bad:
            raise SpecError("request %s: %s" % (req["id"], "; ".join(bad)))
    text = "".join(json.dumps(r, ensure_ascii=True) + "\n" for r in requests)
    try:
        run = subprocess.run(command, input=text.encode("ascii"), stdout=subprocess.PIPE,
                             timeout=300, check=False)
    except (OSError, subprocess.TimeoutExpired) as exc:
        raise SpecError("adapter: %s" % exc)
    if run.returncode != 0:
        raise SpecError("adapter exited with status %d" % run.returncode)
    return read_responses(suite, requests, run.stdout)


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
        elif observed[field] != want or type(observed[field]) is not type(want):
            diffs.append((field, json.dumps(want), json.dumps(observed[field])))
    return diffs


def clause_urls(suite, case):
    standard = suite["profiles"][case["profile"]]["standard"]
    base = suite["sources"][standard]["url"]
    return ["%s#%s" % (base, a) for a in suite["rules"][case["rule"]]["clauses"][standard]]


def verify(suite, cases, command, known_gaps=()):
    """(failures, gaps, passed). A failure is (case, stage, input, diffs)."""
    unknown = sorted(set(known_gaps) - {c["id"] for c in suite["cases"]})
    if unknown:
        raise SpecError("--known-gap: no such case: %s" % ", ".join(unknown))

    def request(rid, profile, url):
        return {"wire": suite["wire"], "id": rid, "profile": profile, "input": {"url": url}}

    first = exchange(suite, [request(c["id"], c["profile"], c["input"]["url"]) for c in cases], command)
    failures, gaps, passed, again = [], [], [], []
    for case in cases:
        res = first[case["id"]]
        if res["outcome"] in GAPS:
            gaps.append((case, res["outcome"]))
            if case["id"] not in known_gaps:
                failures.append((case, "case", case["input"]["url"],
                                 [("outcome", case["expect"]["outcome"], res["outcome"])]))
            continue
        diffs = compare(case["expect"], res)
        if case["id"] in known_gaps:
            diffs.append(("outcome", "the declared gap", res["outcome"]))
        if diffs:
            failures.append((case, "case", case["input"]["url"], diffs))
        else:
            passed.append(case["id"])
        if "reparse" in case:
            text = res.get("observed", {}).get("serialized")
            if text is None:
                failures.append((case, "reparse", case["input"]["url"],
                                 [("serialized", "a string to reparse", "none")]))
            else:
                again.append((case, text))
    if again:
        second = exchange(suite, [request(c["id"] + REPARSE, suite["profiles"][c["profile"]]["reparse"], t)
                                  for c, t in again], command)
        for case, text in again:
            diffs = compare(case["reparse"], second[case["id"] + REPARSE])
            if diffs:
                failures.append((case, "reparse", text, diffs))
            else:
                passed.append(case["id"] + REPARSE)
    failures.sort(key=lambda f: (len(f[2]), f[0]["id"], f[1]))
    return failures, gaps, passed


def report(suite, cases, result, command):
    failures, gaps, passed = result
    for case, stage, url, diffs in failures:
        print("FAIL %s (%s)" % (case["id"], stage))
        print("  input    %s" % json.dumps(url))
        for field, want, got in diffs:
            print("  %s: expected %s, observed %s" % (field, want, got))
        print("  clause   %s" % " ".join(clause_urls(suite, case)))
        print("  rerun    python3 runner/verify.py --case %s --adapter %s"
              % (case["id"], " ".join(shlex.quote(a) for a in command)))
    for case, outcome in gaps:
        print("GAP  %s: %s (not a pass)" % (case["id"], outcome))
    print("%d case(s) selected: %d check(s) passed, %d failed, %d gap(s)"
          % (len(cases), len(passed), len(failures), len(gaps)))
    print("Evidence is bounded by the selected cases and the pinned revisions.")


# --- self-test ---------------------------------------------------------------

# fault of canned_adapter.py -> exit status, and text the report must hold.
FAULTS = {
    "none": (0, "0 failed"),
    "collapse-empty": (1, 'query: expected "", observed null'),
    "invent-empty": (1, 'query: expected null, observed ""'),
    "drop-field": (1, "(field not observed)"),
    "fail-all": (1, "outcome: expected success, observed failure"),
    "unsupported-one": (1, "unsupported (not a pass)"),
    "unsupported-all": (1, "0 check(s) passed"),
    "malformed-json": (2, "malformed response on line"),
    "malformed-id": (2, "malformed response on line"),
    "duplicate-key": (2, "duplicate key"),
    "wrong-wire": (2, "malformed response on line"),
    "unknown-field": (2, "is not a field of the profile"),
    "observed-on-failure": (2, "observed goes with success only"),
    "duplicate": (2, "duplicate response"),
    "missing": (2, "missing response"),
    "skip-reparse": (2, "missing response"),
    "silent": (2, "missing response"),
    "reordered": (2, "reordered responses"),
    "extra": (2, "extra response"),
    "crash": (2, "adapter exited with status 3"),
}


def self_test():
    problems = []

    def run(label, args, code, text, absent=None):
        got = subprocess.run([sys.executable, "-B", os.path.abspath(__file__)] + args,
                             stdout=subprocess.PIPE, stderr=subprocess.STDOUT, check=False)
        out = got.stdout.decode("utf-8")
        ok = got.returncode == code and text in out and (absent is None or absent not in out)
        print("%s %s" % ("ok  " if ok else "FAIL", label))
        if not ok:
            problems.append("%s: exit %d, wanted %d with %r\n%s" % (label, got.returncode, code, text, out))

    canned = ["--adapter", sys.executable, "-B", CANNED, "--fault"]
    for fault, (code, text) in FAULTS.items():
        run("adapter fault %s -> exit %d" % (fault, code), canned + [fault], code, text)
    # The collapse is caught although every serialization is still right.
    run("collapsed empties, serialize cases alone: only the reparse fails",
        ["--profile", "whatwg.serialize"] + canned + ["collapse-empty"], 1, "(reparse)", absent="(case)")
    run("empty selection -> exit 2",
        ["--profile", "rfc3986.source", "--case", "presence.whatwg.general.absent"] + canned + ["none"],
        2, "the selection is empty")
    run("unknown selector -> exit 2", ["--case", "no.such.case"] + canned + ["none"], 2, "no case has")
    run("a declared gap that passes -> exit 1",
        ["--known-gap", "presence.whatwg.general.absent"] + canned + ["none"], 1, "the declared gap")

    name = "families/query-fragment-presence/cases.jsonl"
    edits = {
        "duplicate case id": (name, lambda s: s + s.split("\n")[0] + "\n", "duplicate"),
        "unknown profile": (name, lambda s: s.replace('"whatwg.parse"', '"whatwg.prase"', 1), "unknown profile"),
        "unknown field": (name, lambda s: s.replace('"query": null', '"qeury": null', 1), "not a field"),
        "unknown rule": (name, lambda s: s.replace('"rule": "query.presence"', '"rule": "query.absent"', 1), "unknown rule"),
        "success asserting nothing": (name, lambda s: s.replace(
            '"fields": {"query": null, "fragment": null}', '"fields": {}', 1), "too few members"),
        "empty cases file": (name, lambda s: "", "no case exercises it"),
        "a schema keyword nobody checks": ("schema/case.schema.json", lambda s: s.replace(
            '"required"', '"dependentRequired": {}, "required"', 1), "is not implemented"),
    }
    for label, (rel, edit, text) in edits.items():
        with tempfile.TemporaryDirectory() as tmp:
            copy = os.path.join(tmp, "spec")
            shutil.copytree(ROOT, copy)
            path = os.path.join(copy, rel)
            before = read(path)
            after = edit(before)
            with open(path, "w", encoding="utf-8", newline="") as fh:
                fh.write(after)
            try:
                load_suite(copy)
                message = "accepted"
            except SpecError as exc:
                message = str(exc)
            ok = after != before and text in message
            print("%s bad data: %s" % ("ok  " if ok else "FAIL", label))
            if not ok:
                problems.append("bad data, %s: %s" % (label, message))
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
        try:
            suite = load_suite()
        except (KeyError, TypeError, AttributeError) as exc:
            raise SpecError("a suite file lacks a member: %r" % exc)
        if args.self_test:
            return self_test()
        if args.check_data:
            print("data ok: %d family(ies), %d rule(s), %d case(s), wire version %d"
                  % (len(suite["families"]), len(suite["rules"]), len(suite["cases"]), suite["wire"]))
            return 0
        if not args.adapter:
            raise SpecError("name an adapter command, --check-data or --self-test")
        cases = select(suite["cases"], args.family, args.profile, args.case)
        result = verify(suite, cases, args.adapter, args.known_gap)
        report(suite, cases, result, args.adapter)
        return 1 if result[0] else 0
    except SpecError as exc:
        print("ERROR %s" % exc)
        return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
