# Portable URL cases

What the URL standards require, as data that any implementation can run. This
is a pilot: one family on query and fragment presence, and whatever small
families have tested the format since. Nothing here needs R or the rurl
package. To read the cases, open the `REFERENCE.md` in a directory under
[families/](families/); it is generated from them.

## Layout

| Path | Holds |
|---|---|
| `suite.json` | The wire version, and each standard's pinned revision |
| `profiles.json` | What each profile runs, under which standard, and the fields it can observe |
| `schema/` | JSON Schemas for a request, a response and a case |
| `families/NAME/family.json` | A family's rules, clauses, exclusions, evidence revision and reviewer |
| `families/NAME/cases.jsonl` | Its cases, one JSON object per line |
| `families/NAME/REFERENCE.md` | The generated page: rules, clauses, examples, contrasts |
| `faults.json` | Damaged data and answers that every verifier must catch |
| `runner/verify.py` | The independent verifier (Python 3, standard library only) |
| `runner/canned_adapter.py` | An adapter that answers from the cases, or badly on request |

A family is found by its directory. No runner or gate keeps a list to add it
to. `profiles.json` is shared: a family that needs a new profile, or a new field
in one, changes it first and alone.

## Running

```sh
python3 runner/verify.py --check-data
python3 runner/verify.py --self-test
python3 runner/verify.py --adapter python3 runner/canned_adapter.py
python3 runner/verify.py --case CASE --adapter COMMAND
```

Exit status 0 is a pass. 1 is a wrong answer: a value or outcome that differs,
an asserted field the adapter did not observe, or an undeclared gap. 2 is bad
data, an empty selection, or a response stream that breaks the protocol, which
includes a request with no response.

## Shared faults

`faults.json` holds a small sample suite, the right answers to it, and a list
of faults. Every verifier must give the listed result for each. `file` is
damaged by replacing the first `old` with `new` (`times` over), or replaced
whole when there is no `old`; `first` and `second` are the answers to the two
passes. The result is `refused` (text the error must hold), or the checks that
end in `fails`, `gaps` and `passes`. A new protocol or data rule starts with a
fault here.

## Expectations

- `expect.outcome` is `success` or `failure`. A parse failure carries no
  fields. A WHATWG validation error that does not stop the parser is a
  success. `success` means that the WHATWG parser did not return failure, or
  that the input matches the RFC 3986 grammar. It does not mean that the URL
  is usable.
- A field left out of `expect.fields` asserts nothing.
- `null` asserts that the field was observed and is null. The empty string is
  a third, different answer. A field the adapter did not observe fails the
  case.
- Values are compared exactly.
- `reparse` is checked in a second pass: the runner sends the string the
  adapter serialized back through the profile's `reparse` profile. A right
  string can hide a wrong intermediate state.

Expected values are derived from the clauses each rule cites, at the revision
in `suite.json`. They are never refreshed from an implementation. A change to
an expectation raises the family's `evidence.revision`.

## Wire format, version 1

The adapter is a command. It reads one request per line and writes one response
per line, in the same order, in UTF-8, each line ending in a newline, and exits
with status 0. It receives no expectation.

    {"wire": 1, "id": "presence.whatwg.special.empty-query", "profile": "whatwg.parse", "input": {"url": "https://example.com/x?"}}
    {"wire": 1, "id": "presence.whatwg.special.empty-query", "outcome": "success", "observed": {"query": "", "fragment": null}}

- `outcome` is `success`, `failure`, `unsupported` (this adapter does not
  implement the profile, or cannot observe the case) or `unrepresentable` (its
  language cannot hold the input). The last two are gaps. They are reported
  apart, never counted as passes, and fail the run unless `--known-gap` names
  the case; a named gap that is answered also fails. A gap in the second pass
  is named by the case and `/reparse`.
- `observed` goes with `success` only. Its keys are fields of the profile. An
  adapter reports what it observed: it does not reparse the input to fill in a
  field, and it leaves out what it cannot observe.
- `input.url` is Unicode text. Control characters are JSON escapes for
  themselves. Input that is not Unicode text has no form in version 1.
- For `rfc3986.resolve`, `input.url` is a URI reference and `input.base` is
  the required base URI as text. Use strict resolution with no preliminary
  normalization of the base. Report the target URI in `observed.resolved`.
  Both verifiers reject a base on any other operation.
- `note` is for a reader and is never compared.

The wire version changes when an existing adapter or verifier would misread the
new messages. A new profile, a new field in a profile and a new family do not
change it: an adapter that lacks them is told so by the cases that need them.
