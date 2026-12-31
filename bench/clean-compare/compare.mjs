// compare.mjs CASES ANSWERS PSL [OUT.json]: judge every answer. Exit 1 if a row differs, fails or joins without an announcement.
import { readFileSync, writeFileSync } from 'node:fs';
import { judge, verdict, hex, plain } from './judge.mjs';
import { load } from './psl.mjs';
const [cases, answers, list, out] = process.argv.slice(2), lines = f => readFileSync(f, 'utf8').split('\n').filter(Boolean).map(l => JSON.parse(l));
const urls = JSON.parse(readFileSync(cases + '/urls.json', 'utf8')), sets = lines(cases + '/sets.jsonl'), got = new Map(), expect = judge(load(list));
for (const a of lines(answers)) { if (got.has(a.id)) throw new Error('two answers to set ' + a.id); got.set(a.id, a); }
for (const id of got.keys()) if (!sets.some(s => s.id === id)) throw new Error('answer to an unknown set ' + id);
let announced = 0; const loose = k => hex(plain(k)); const count = {}, topics = {}, bad = {}, joins = {}, silent = {}, problems = {};
const add = (o, k, row) => { const g = o[k] ??= { n: 0, rows: [] }; g.n++; g.rows.push(row); g.rows.sort((a, b) => a.size - b.size); g.rows.length = Math.min(g.rows.length, 12); };
// Causes found so far, by what the URL and the options have in common. They only sort the list: a row of one still counts as a difference
const CAUSE = [
  ['plus beside a stray %', (u, o, w) => o.decode_plus && w.join() === 'query' && /=[^&#]*%(?![0-9a-f]{2})/i.test(u) && /=[^&#]*\+/.test(u)],
  ['escaped letter and case_handling', (u, o, w) => /^(lower|upper)$/.test(o.case_handling) && w.join() === 'path' && /%(4[1-9a-f]|5[0-9a]|6[1-9a-f]|7[0-9a])/i.test(u)],
  ['RFC 3986, infer reads tel:123 and example.com:8080 as hosts', (u, o, w) => o.url_standard === 'rfc3986' && o.scheme_policy === 'infer' && w.join() === 'expected NA' && /^[^/?#:]+:\d+([/?#]|$)/.test(u)],
  ['RFC 3986, strip on a URL without a host', (u, o, w) => o.url_standard === 'rfc3986' && o.protocol_handling === 'strip' && /^https?:(?!\/\/[^/?#:@])/i.test(u)],
  ['host with _ or a bad xn-- label', (u, o, w) => w.join() === 'host' && /_[^/?#]*\.|xn--(evil-|8i7caa|www-|a)\./i.test(u) && ('subdomain_levels_to_keep' in o || /^(add|if_no_subdomain)$/.test(o.www_handling))],
];
const cause = (u, o, w) => CAUSE.find(c => c[1](u, o, w))?.[0];
const key = e => e === null ? 'NA' : [e.scheme[0], e.host[0], e.port, e.path[0] || '/', e.query.any ? '?' : e.query.list[0]].join(' ');
// Every way to read a URL that the help leaves open. A silent case explains a join only if the two URLs share one of them
const ways = e => { const out = new Set(); for (const r of e.readings) if (r) for (const a of r.scheme) for (const b of r.host) for (const p of r.path) for (const q of r.query.any ? ['?'] : r.query.list) out.add([a, b, r.port, p || '/', q].join(' ')); return [...out]; };
const share = (a, b) => { const x = ways(a), y = ways(b), cut = k => k.slice(0, k.lastIndexOf(' ')); return x.some(k => y.some(m => k === m || loose(k) === loose(m) || ((k.endsWith(' ?') || m.endsWith(' ?')) && cut(k) === cut(m)))); };
for (const s of sets) {
  const a = got.get(s.id), groups = new Map(), size = JSON.stringify(s.opts).length;
  const fine = a && !(a.problem && a.problem.length) && Array.isArray(a.answer) && a.answer.length === s.urls.length;
  if (!fine) add(problems, String(a?.problem?.[0] || 'no answer').slice(0, 120), { opts: s.opts, size });
  s.urls.forEach((n, i) => {
    const u = urls[n], x = fine ? a.answer[i] : undefined, e = expect(u, s.opts), r = fine ? verdict(e, x === undefined ? 0 : x) : { v: 'failed', why: ['problem'] };
    count[r.v] = (count[r.v] || 0) + 1; const row = { u, opts: s.opts, got: x, expected: e.readings.map(key), size: size + u.length };
    if (r.v === 'undecided') { for (const t of e.topics) add(topics, t, row); }
    else if (r.v !== 'agree') add(bad, (cause(u, s.opts, r.why) ? 'CAUSE ' + cause(u, s.opts, r.why) : r.v + ': ' + r.why.join('+')) + (cause(u, s.opts, r.why) ? '' : e.topics.length ? ' [' + e.topics.join(' ') + ']' : ''), row);
    if (typeof x === 'string') { if (!groups.has(x)) groups.set(x, []); groups.get(x).push({ u, e }); }
  });
  for (const [x, g] of groups) { // the main question
    const first = new Map(); for (const m of g) for (const k of [key(m.e.readings.find(Boolean) ?? null)]) if (!first.has(k)) first.set(k, m);
    const m = [...first.values()]; announced += new Set(g.map(y => y.u)).size - m.length; for (let i = 1; i < m.length; i++) {
      const t = [...new Set([...m[0].e.topics, ...m[i].e.topics])], row = { a: m[0].u, b: m[i].u, opts: s.opts, got: x, expected: [key(m[0].e.readings.find(Boolean) ?? null), key(m[i].e.readings.find(Boolean) ?? null)], size: size + m[0].u.length + m[i].u.length };
      if (t.length === 0 && m[0].e.readings.some(e => e?.loose) && loose(row.expected[0]) === loose(row.expected[1])) t.push('escape-spelling');
      if (t.length && share(m[0].e, m[i].e)) add(silent, t.sort().join(' '), row); else add(joins, t.length ? 'not explained by ' + t.sort().join(' ') : 'join', row);
    }
  }
}
const n = o => Object.values(o).reduce((s, g) => s + g.n, 0);
const fresh = Object.entries(bad).reduce((t, [k, g]) => t + (k.startsWith('CAUSE') ? 0 : g.n), 0) + n(joins) + n(problems); console.log('without a known cause', fresh); console.log('rows', count, '\nURLs joined as the help says', announced, ' unannounced joins', n(joins), ' joins where the help is silent', n(silent), ' sets without an answer', n(problems));
const show = (h, o, k = 3) => { console.log('\n== ' + h); for (const [name, g] of Object.entries(o).sort((a, b) => b[1].n - a[1].n)) { console.log(` ${name}: ${g.n}`); for (const r of g.rows.slice(0, k)) console.log('    ' + JSON.stringify({ ...r, size: undefined })); } };
show('differs, spelling, failed', bad); show('problems', problems); show('unannounced joins', joins, 12); show('undecided, by topic', topics, 1); show('joins where the help is silent', silent, 1);
if (out) writeFileSync(out, JSON.stringify({ count, topics, bad, joins, silent, problems }));
process.exitCode = (count.differs || count.failed || n(joins)) ? 1 : 0;
