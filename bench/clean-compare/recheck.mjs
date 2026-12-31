// recheck.mjs CASES ANSWERS PSL: look at every recorded answer for what the known gaps of the judge (RULES.md) could hide. Prints counts;
// lost0, marker, unchecked, letters and hosts should be 0. Rows are shown for a person to read.
import { readFileSync } from 'node:fs';
import { domainToASCII } from 'node:url';
import { judge, verdict } from './judge.mjs';
import { load } from './psl.mjs';
const [cases, answers, list] = process.argv.slice(2), lines = f => readFileSync(f, 'utf8').split('\n').filter(Boolean).map(l => JSON.parse(l));
const urls = JSON.parse(readFileSync(cases + '/urls.json', 'utf8')), got = new Map(lines(answers).map(r => [r.id, r.answer])), expect = judge(load(list));
const host = s => { const m = s.match(/^(?:[a-z][a-z0-9+.-]*:)?\/\/([^/?#]*)/i); if (!m) return null; let t = m[1].replace(/^.*@/, '').replace(/:\d*$/, '').toLowerCase(); return bare(t); };
const bare = h => { let t = h; try { t = decodeURIComponent(h); } catch {} return (domainToASCII(t) || t.toLowerCase()).replace(/^(www\d*\.)+/, ''); };
const slashes = u => u.trim().replace(/^([a-z][a-z0-9+.-]*:)[\\/]*/i, '$1//').replace(/\\/g, '/');
// The letters outside ASCII of a path in their order: r if readable, e if written as escapes
const letters = p => [...p.matchAll(/((?:%[c-f][0-9a-f](?:%[89ab][0-9a-f]){1,3}))|([^\0-\x7f])/gi)].flatMap(m => { if (m[2]) return ['r' + m[2]]; try { return [...decodeURIComponent(m[1])].map(c => 'e' + c); } catch { return []; } });
const n = { rows: 0, differ: 0, lost0: 0, marker: 0, unchecked: 0, empty: 0, withLetters: 0, letters: 0, hosts: 0 }, show = [];
for (const s of lines(cases + '/sets.jsonl')) s.urls.forEach((i, k) => {
  const u = urls[i], x = got.get(s.id)[k], o = s.opts, e = expect(u, o), v = verdict(e, x).v; n.rows++;
  if (/zq[0-9a-f]+qz/.test(u)) n.marker++; if (e.topics.includes('unchecked')) n.unchecked++;
  if (typeof x !== 'string') return;
  if (/^(keep|strip_default)$/.test(o.port_handling) && /^[^?#]*:0+([/?#]|$)/.test(u) && !/:0+$/.test(x.split(/[?#]/)[0].replace(/(:0+)\/.*$/, '$1'))) { n.lost0++; show.push(['lost0', u, x, o]); }
  if (x === '' || x === '/' || /^data:\/?$/.test(x)) n.empty++;
  if (v !== 'agree' && v !== 'undecided') { // a differing row: its host is the given one or an expected one
    n.differ++; const a = host(x) ?? host('//' + x), g = host(slashes(u)) ?? host('//' + slashes(u));
    if (a !== g && !e.readings.filter(Boolean).some(r => r.host.map(bare).includes(a))) { n.hosts++; show.push(['hosts', u, x, o]); }
  }
  if (o.url_standard !== 'rfc3986' && (o.path_encoding ?? 'keep') === 'keep' && (o.case_handling ?? 'lower_host') === 'lower_host' && o.protocol_handling !== 'strip' && /^\s*(https?|ftp|file):/i.test(u)) {
    const head = u.trim().split(/[?#]/)[0], p = /^file:/i.test(head) ? head.replace(/^file:[\\/]{0,2}[^\\/]*/i, '') : slashes(head).replace(/^[a-z]+:\/*[^/]*/i, ''), a = letters(p); if (!a.length) return;
    n.withLetters++; const b = letters(x.split(/[?#]/)[0].replace(/^[a-z]+:\/\/[^/]*/i, '')); let j = 0; for (const t of a) if (t === b[j]) j++;
    if (j !== b.length || (a.length !== b.length && !/(^|\/)(\.|%2e){2}(\/|$)/i.test(p.replace(/\\/g, '/')))) { n.letters++; show.push(['letters', u, x, o]); }
  }
});
console.log(JSON.stringify(n)); for (const r of show.slice(0, 20)) console.log('  ', JSON.stringify(r));
