// damage.mjs CASES ANSWERS PSL BASE: damage right answers, once per kind, and see that compare.mjs notices each
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
const [cases, answers, psl, base] = process.argv.slice(2), here = new URL('.', import.meta.url).pathname, dir = mkdtempSync(tmpdir() + '/damage-');
const rows = readFileSync(answers, 'utf8').split('\n').filter(Boolean).map(l => JSON.parse(l)); let missed = 0;
const at = rows.findIndex(r => r.answer?.filter(x => /^https:\/\/[a-z.]+\/a$/.test(x || '')).length > 1), i = rows[at].answer.findIndex(x => /^https:\/\/[a-z.]+\/a$/.test(x || ''));
const put = f => r => { r[at].answer[i] = f(r[at].answer[i]); };
const D = {
  'a set without an answer': r => { r.splice(at, 1); }, 'two answers to one set': r => { r.push(r[at]); }, 'an unknown set': r => { r.push({ id: 1e9, answer: [] }); },
  'no text': r => { r[at].answer = null; }, 'one answer less': r => { r[at].answer.pop(); }, 'one answer more': r => { r[at].answer.push(null); }, 'an error beside the answers': r => { r[at].problem = ['odd']; },
  'NA': put(() => null), 'a number': put(() => 1), 'a list': put(x => [x]), 'empty text': put(() => ''), 'another host': put(x => x.replace('//', '//x')), 'another scheme': put(x => x.replace('https', 'http')), 'no scheme': put(x => x.slice(8)),
  'a port': put(x => x.replace(/\/a$/, ':8080/a')), 'a login': put(x => x.replace('//', '//u@')), 'an empty login': put(x => x.replace('//', '//@')), 'a fragment': put(x => x + '#'), 'a query': put(x => x + '?a=1'), 'a slash': put(x => x + '/'), 'capitals in the path': put(x => x.replace(/a$/, 'A')),
  'an escape': put(x => x.replace(/a$/, '%61')), 'a blank at the end': put(x => x + ' '), 'a line break inside': put(x => x.replace(/a$/, '\na')), 'text that is no URL': put(() => 'https://[/'),
};
for (const [name, f] of Object.entries(D)) {
  const r = structuredClone(rows); f(r); writeFileSync(dir + '/a.jsonl', r.map(x => JSON.stringify(x)).join('\n') + '\n');
  const p = spawnSync(process.execPath, [here + 'compare.mjs', cases, dir + '/a.jsonl', psl], { encoding: 'utf8', maxBuffer: 1e9 }), n = Number(p.stdout.match(/^without a known cause (\d+)/m)?.[1] ?? NaN);
  const ok = n > Number(base) || /two answers|unknown set/.test(p.stderr); missed += !ok; console.log((ok ? 'noticed  ' : 'MISSED   ') + name);
}
console.log(Object.keys(D).length, 'kinds of damage,', missed, 'missed'); process.exitCode = missed ? 1 : 0;
