// The Public Suffix List as its published text says (a wildcard's parent is no suffix by itself), written for this comparison.
import { readFileSync } from 'node:fs';
import { domainToASCII } from 'node:url';
export function load(file) {
  const sets = { icann: new Set(), private: new Set() }; let at = null;
  for (const line of readFileSync(file, 'utf8').split('\n')) {
    if (line.includes('===BEGIN ICANN')) at = 'icann'; else if (line.includes('===BEGIN PRIVATE')) at = 'private';
    else if (line.includes('===END')) at = null;
    const r = line.trim().split(/\s/)[0]; if (!r || r.startsWith('//') || !at) continue;
    const mark = r.startsWith('!') ? '!' : r.startsWith('*.') ? '*.' : ''; sets[at].add(mark + domainToASCII(r.slice(mark.length)));
  }
  const memo = new Map();
  // {suffix, domain}: domain is null for a host that is a suffix; both null where no rule matches
  return function parts(host, source = 'all') {
    const key = source + ' ' + host; let out = memo.get(key); if (out) return out;
    const has = r => (source !== 'private' && sets.icann.has(r)) || (source !== 'icann' && sets.private.has(r));
    const l = host.split('.'); let n = 0, exception = 0;
    for (let i = 0; i < l.length; i++) {
      const name = l.slice(i).join('.'), len = l.length - i;
      if (has('!' + name)) exception = Math.max(exception, len - 1);
      if (has(name)) n = Math.max(n, len);
      if (i > 0 && has('*.' + name)) n = Math.max(n, len + 1);
    }
    n = exception || n;
    out = !n ? { suffix: null, domain: null } : { suffix: l.slice(-n).join('.'), domain: l.length > n ? l.slice(-n - 1).join('.') : null };
    memo.set(key, out); return out;
  };
}
