// tools-compare.mjs WORK PSL OUT.json: each tool against rurl, and the judge says who is right. Spelling is left out: see LEFT_OUT.
import { readFileSync, writeFileSync } from 'node:fs';
import { judge, verdict, hex, plain } from './judge.mjs';
import { load } from './psl.mjs';
import { SETTINGS } from './tools.mjs';
const [w, list, out] = process.argv.slice(2), lines = f => readFileSync(`${w}/${f}.jsonl`, 'utf8').split('\n').filter(Boolean).map(l => JSON.parse(l));
const urls = JSON.parse(readFileSync(w + '/urls.json', 'utf8')), expect = judge(load(list)), of = {}, tool = {};
for (const a of lines('rurl')) of[a.id] = a; for (const f of ['py', 'js', 'go', 'java']) for (const a of lines(f)) { if (tool[a.id]) throw new Error('twice ' + a.id); tool[a.id] = a; }
const dec = s => hex(s.replace(/\+/g, ' ').replace(/(?:%[0-9a-f]{2})+/gi, x => { try { return decodeURIComponent(x); } catch { return x; } })); // a stray % stays, as in the URL Standard
// What two answers are compared by: scheme, host, port, path, query. The spelling of escapes is gone, and so is what LEFT_OUT.all names
export function neutral(text, sorted) {
  let u; try { u = new URL(text); } catch { return null; }
  const path = hex(plain(u.pathname)).replace(/%(?:21|24|26|27|28|29|2A|2B|2C|3A|3B|3D|40|5B|5D|5E|7C|22|3C|3E|60|7B|7D)/g, x => decodeURIComponent(x)) || '/';
  const q = u.search.slice(1).split('&').filter(Boolean).map(t => { const i = t.indexOf('='); return JSON.stringify(i < 0 ? [dec(t), ''] : [dec(t.slice(0, i)), dec(t.slice(i + 1))]); });
  return { scheme: u.protocol, host: u.hostname, port: u.port, path, query: (sorted ? q.sort() : q).join('&') };
}
const report = {}, crowd = new Map();
for (const s of SETTINGS) {
  const a = tool[s.id]?.answer, r = of[s.id], n = {}, ex = {}; report[s.id] = { n, ex };
  if (!Array.isArray(a) || a.length !== urls.length || !Array.isArray(r?.answer) || r.answer.length !== urls.length || r.problem?.length) { n['NO ANSWERS'] = urls.length; process.exitCode = 1; continue; }
  urls.forEach((u, i) => {
    if (s.http && /^\s*(?!https?:)[a-z][a-z0-9+.-]*:(?!\d)/i.test(u)) { n['left out: another scheme'] = (n['left out: another scheme'] || 0) + 1; return; }
    const e = expect(u, s.rurl), v = verdict(e, r.answer[i]), row = { u, tool: a[i], rurl: r.answer[i], judge: v.v, topics: e.topics }; let k;
    const refused = a[i] === null || typeof a[i] !== 'string' || a[i] === '', x = refused ? null : neutral(a[i], s.sorted), y = r.answer[i] === null ? null : neutral(r.answer[i], s.sorted);
    if (refused || !x) k = r.answer[i] === null ? 'both refuse' : (refused ? 'only the tool refuses' : 'the answer of the tool is no URL');
    else if (r.answer[i] === null) k = /^[a-z][a-z0-9+.-]*:/i.test(u.trim()) ? 'only rurl refuses' : 'only rurl refuses, no scheme';
    else if (!y) k = 'rurl: unreadable'; else {
      const d = Object.keys(x).filter(z => x[z] !== y[z]);
      k = d.length ? 'differ: ' + d.join('+') : 'agree'; for (const z of d) { const c = JSON.stringify([z, u, x[z], y[z]]); if (!crowd.has(c)) crowd.set(c, { tools: new Set(), topics: e.topics, judge: v.v }); crowd.get(c).tools.add(s.tool); }
    }
    k += v.v === 'agree' ? '' : ' (judge: ' + v.v + ')'; n[k] = (n[k] || 0) + 1; const g = ex[k] ??= []; g.push(row); g.sort((p, q) => p.u.length - q.u.length); g.length = Math.min(g.length, 40);
  });
}
for (const [id, { n, ex }] of Object.entries(report)) { console.log('== ' + id); for (const [k, c] of Object.entries(n).sort((p, q) => q[1] - p[1])) { console.log(`  ${k}: ${c}`); if (!/^(agree|both refuse|left out.*)$/.test(k)) for (const x of ex[k].slice(0, 4)) console.log('      ' + JSON.stringify([x.u, x.tool?.refused ? 'refused' : x.tool, x.rurl, ...x.topics])); } }
const many = [...crowd].filter(([, c]) => c.tools.size > 1); const shape = ([c, m]) => { const [z, u, x, y] = JSON.parse(c); return z + ' ' + m.judge + ' ' + m.topics.join(' ') + ' | ' + [...m.tools].sort().join(', '); };
const g = {}; for (const m of many) (g[shape(m)] ??= []).push(m[0]);
console.log('== two tools or more agree against rurl:', many.length); for (const [k, v] of Object.entries(g).sort((a, b) => b[1].length - a[1].length)) { console.log('  ' + k + ': ' + v.length); const seen = new Set(); for (const c of v.sort((a, b) => a.length - b.length)) { const [z, , x, y] = JSON.parse(c), id = x + '\n' + y; if (seen.has(id)) continue; seen.add(id); if (seen.size > 14) break; console.log('      ' + c); } }
report.crowd = g; writeFileSync(out, JSON.stringify(report));
