// The rules of RULES.md as code (numbers in brackets). expect(url, opts) gives the parts that a right answer has, each with every
// value that is possible: the first is ours, more than one means that the help is silent, and `topics` says on what.
import { domainToUnicode, domainToASCII } from 'node:url';
const WEB = ['http', 'https', 'ftp', 'ftps', 'file'], HTTP = ['http', 'https'];
const uniq = a => [...new Set(a)];
const UNRESERVED = /%(4[1-9A-F]|5[0-9A]|6[1-9A-F]|7[0-9A]|3[0-9]|2[DE]|5F|7E)/gi;
export const plain = s => s.replace(UNRESERVED, (_, h) => String.fromCharCode(parseInt(h, 16)));
export const hex = s => s.replace(/%[0-9a-f]{2}/gi, x => x.toUpperCase());
// Escapes of valid UTF-8 outside ASCII, one character each
const TEXT = /(?:%[c-f][0-9a-f](?:%[89ab][0-9a-f]){1,3})/gi;
const eachText = (s, f) => s.replace(TEXT, x => { try { const c = decodeURIComponent(x); return [...c].map(f).map(y => encodeURI(y)).join(''); } catch { return x; } });
const parse = s => { try { return new URL(s); } catch { return null; } };
// The text the URL parser reads (W 4.4): no controls or spaces at the ends, no tabs and line breaks
const bare = s => s.replace(/^[\0-\x20]+|[\0-\x20]+$/g, '').replace(/[\t\n\r]/g, '');
const glob = (p, cs) => new RegExp('^' + p.split('*').map(x => x.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')).join('[^]*') + '$', cs ? '' : 'i');
const SEO = { scheme_acceptance: 'web', protocol_handling: 'https', www_handling: 'strip', trailing_slash_handling: 'strip',
  index_page_handling: 'strip', host_encoding: 'unicode', query_handling: 'drop', port_handling: 'exclude' };
const BASE = { protocol_handling: 'keep', www_handling: 'none', source: 'all', case_handling: 'lower_host', trailing_slash_handling: 'none',
  index_page_handling: 'keep', path_normalization: null, scheme_relative_handling: 'keep', subdomain_levels_to_keep: null, host_encoding: 'keep',
  path_encoding: 'keep', query_handling: 'drop', params_keep: [], params_drop: [], params_case_sensitive: false, sort_params: false,
  empty_param_handling: 'keep', decode_plus: false, port_handling: 'exclude', scheme_policy: 'require', scheme_acceptance: 'general',
  credential_handling: 'strip' };
export const full = o => ({ ...BASE, ...(o.profile === 'seo' ? SEO : {}), ...o });
const INDEX = /^(?:index|default)\.(?:html|htm|xhtml|shtml|php[3-8]?|phtml|aspx?|jsp|jsf|do|cfm|cgi|pl|py)$/i;

export function judge(psl) {
  function hosts(host, o, T) { // [7]-[14]
    let isW = h => /^www\d*\./.test(h);
    if (host.startsWith('[') || /^[0-9.]+$/.test(host) || !host) return [host];
    if (o.www_handling === 'none' && o.subdomain_levels_to_keep === null) return [host];
    if (host.endsWith('.')) { T.add('final-dot'); const r = hosts(host.slice(0, -1), o, new Set()); return uniq([host, ...r, ...r.map(x => x + '.')]); }
    const all = psl(host), src = psl(host, o.source); let list = [host];
    if (o.subdomain_levels_to_keep !== null) {
      const cut = d => {
        let sub = host === d ? [] : host.slice(0, -d.length - 1).split('.');
        let lead = sub.length && isW(sub[0] + '.') ? sub.shift() + '.' : '';
        const keep = o.subdomain_levels_to_keep ? sub.slice(-o.subdomain_levels_to_keep) : [], gone = sub.length > keep.length;
        if (gone && lead) lead = 'www.';
        const h = [...keep, d].join('.');
        if (lead && sub.length && isW(sub[0] + '.')) { T.add('www-twice'); return [lead + h, h, host]; }
        return [lead + h];
      };
      if (src.domain) list = cut(src.domain);
      else if (!src.suffix) { T.add('unknown-suffix'); const l = host.split('.'); list = uniq([host, ...(l.length > 1 ? cut(l.slice(-2).join('.')) : []), ...cut(host)]); }
    }
    if (o.www_handling === 'none') return list;
    const strip = h => { // every front www. that is no part of the domain or suffix [10]
      const steps = [h];
      while (isW(h)) { const p = psl(h); if (p.suffix === h || p.domain === h) break; h = h.replace(/^www\d*\./, ''); steps.push(h); if (!p.suffix) break; }
      return steps;
    };
    const add = h => {
      const s = o.source === 'icann' ? 'icann' : 'all', a = psl(h, s), b = psl('www.' + h, s);
      const same = a.domain && a.domain === b.domain; return same ? 'www.' + h : h;
    };
    return uniq(list.flatMap(h => {
      const p = psl(h);
      if (!p.suffix) { T.add('unknown-suffix'); return [h, h.replace(/^www\d*\./, ''), h.replace(/^(www\d*\.)+/, ''), 'www.' + h, h.replace(/^www\d*\./, 'www.')]; }
      const own = isW(h) && (p.suffix === h || p.domain === h);
      if (o.www_handling === 'strip') {
        const s = strip(h); if (s.length > 2 && o.profile !== 'seo') { T.add('www-twice'); return [s.at(-1), ...s]; }
        return [s.at(-1)];
      }
      if (own) return [h];
      if (o.www_handling === 'add') return [isW(h) ? h.replace(/^www\d*\./, 'www.') : add(h)];
      if (isW(h)) { if (!h.startsWith('www.')) { T.add('www2-if-no-subdomain'); return [h, h.replace(/^www\d+\./, 'www.')]; } return [h]; }
      const bareHost = psl(h, o.source === 'icann' ? 'icann' : 'all').domain === h;
      if (o.source === 'private' && bareHost && psl(h, 'private').domain !== h) { T.add('source-private'); return [add(h), h]; }
      return [bareHost ? add(h) : h];
    }));
  }
  function ends(p, o, T) { // [20]-[22], [25]
    const slash = o.trailing_slash_handling, seg = x => x.slice(x.lastIndexOf('/') + 1), cut = x => x.slice(0, x.lastIndexOf('/') + 1);
    const run = (x, idx) => {
      if (slash === 'strip') { let y; do { y = x; x = x.replace(/\/+$/, ''); if (idx && INDEX.test(idx(seg(x)))) x = cut(x); } while (x !== y); return [x]; }
      const out = [x];
      if (idx) {
        if (INDEX.test(idx(seg(x)))) { let y = cut(x); out[0] = y; const again = y.replace(/\/+$/, ''); if (INDEX.test(idx(seg(again)))) { T.add('index-then-slash'); do { y = cut(y.replace(/\/+$/, '')); out.push(y); } while (INDEX.test(idx(seg(y.replace(/\/+$/, ''))))); } }
        else if (x.endsWith('/') && INDEX.test(idx(seg(x.replace(/\/+$/, ''))))) { T.add('index-then-slash'); let y = x; do { y = cut(y.replace(/\/+$/, '')); out.push(y); } while (INDEX.test(idx(seg(y.replace(/\/+$/, ''))))); }
      }
      return slash === 'add' ? out.map(y => y.endsWith('/') ? y : y + '/') : out;
    };
    if (o.index_page_handling !== 'strip') return run(p, null);
    const a = run(p, x => x), b = run(p, plain); // with "decode" p is plain already
    if (a.join('\n') !== b.join('\n')) T.add('escaped-index');
    return uniq([...a, ...b]);
  }
  function paths(p, o, T) {
    const collapse = x => o.path_normalization === 'both' ? x.replace(/\/{2,}/g, '/') : x;
    let list = [collapse(p)];
    if (o.path_encoding === 'decode') list = list.map(plain);
    list = uniq(list.flatMap(x => ends(x, o, T)));
    if (o.case_handling === 'lower' || o.case_handling === 'upper') {
      const f = o.case_handling === 'lower' ? c => c.toLowerCase() : c => c.toUpperCase(); let odd = false;
      const one = c => { if (c.codePointAt(0) > 127 && ([...f(c)].length > 1 || /[ßİıſςΣ]/u.test(c) || [...c.toUpperCase()].length > 1)) odd = true; return f(c); };
      const simple = c => [...f(c)].length > 1 ? c : f(c), ascii = s => s.replace(/%[0-9A-F]{2}|[A-Za-z]/gi, x => x[0] === '%' ? x : f(x));
      const a = list.map(x => eachText(ascii(plain(x)), one));
      if (odd) { T.add('odd-case'); list = uniq([...a, ...list.map(x => eachText(ascii(plain(x)), simple)), ...list.map(x => ascii(plain(x)))]); } else list = a;
    }
    if (o.path_encoding === 'encode') { // [24]
      const pct = r => x => x.replace(r, c => '%' + c.charCodeAt(0).toString(16).toUpperCase());
      const more = uniq([...list, ...list.map(pct(/[\^|[\]{}"`<>\\]/g)), ...list.map(pct(/[^A-Za-z0-9\-._~/%]/g))]); if (more.length > list.length) T.add('encode-ascii'); list = more;
    }
    return list;
  }
  function queries(q, o, T) { // [26]-[34]; q without "?", as the standard writes it
    if (o.query_handling === 'drop' || !q) return { list: [null] };
    const cs = o.params_case_sensitive, K = [].concat(o.params_keep || []).map(x => glob(x, cs)), D = [].concat(o.params_drop || []).map(x => glob(x, cs));
    const known = [glob('utm_source', cs), glob('gclid', cs)], maybe = /^(utm_?.*|.*clid|gclsrc|_?g[abc].*|_gl|w?braid|gad_.*|mc_.*|fb.*|hsa_.*|_hs.*|srsltid|igsh.*|mkt_.*)$/i;
    const dec = s => { try { return decodeURIComponent(s.replace(/\+/g, ' ')); } catch { return unescape(s); } };
    const choose = name => { // true: stays
      const k = K.some(r => r.test(name)), d = D.some(r => r.test(name));
      if (o.query_handling === 'keep') return [true, k];
      if (k && d) { T.add('keep-and-drop'); return [null, k]; }
      if (o.query_handling === 'allow') return [k, k];
      if (k) return [true, k]; if (d) return [false, k];
      if (known.some(r => r.test(name))) return [false, k];
      if (maybe.test(name)) { T.add('tracker-list'); return [null, k]; }
      return [true, k];
    };
    const removes = o.query_handling === 'filter' || o.query_handling === 'allow' || o.sort_params;
    const options = q.split('&').map(t => {
      if (t === '') { if (removes) return [null]; if (o.decode_plus || o.empty_param_handling === 'drop') { T.add('empty-part'); return ['', null]; } return ['']; }
      const eq = t.indexOf('='), n = eq < 0 ? t : t.slice(0, eq), v = eq < 0 ? null : t.slice(eq + 1), out = new Set();
      const names = uniq([n, plain(n), dec(n)]), res = names.map(choose);
      if (new Set(res.map(String)).size > 1) T.add('escaped-name');
      for (const [stay, saved] of res) for (const s of stay === null ? [true, false] : [stay]) {
        if (!s) { out.add(null); continue; }
        if (o.empty_param_handling === 'drop' && !v && !(o.query_handling === 'filter' && saved)) { out.add(null); continue; }
        out.add(v && o.decode_plus && !/%(?![0-9A-Fa-f]{2})/.test(v) ? n + '=' + v.replace(/\+/g, '%20') : t);
      }
      return [...out];
    });
    let list = [[]]; for (const c of options) { list = list.flatMap(x => c.map(y => y === null ? x : [...x, y])); if (list.length > 256) return { any: true }; }
    const name = t => t.split('=')[0]; let loose = false;
    if (o.sort_params) {
      loose = list.some(x => x.some(t => !/^[a-z0-9]*$/.test(name(t))) && new Set(x.map(name)).size > 1); if (loose) T.add('sort-order');
      list = list.map(x => x.map((t, i) => [t, i]).sort((a, b) => name(a[0]) < name(b[0]) ? -1 : name(a[0]) > name(b[0]) ? 1 : a[1] - b[1]).map(y => y[0]));
    }
    return { list: uniq(list.map(x => x.length ? x.join('&') || null : null)), loose };
  }
  function read(url, o, T) { // [1]-[4]: every reading that is possible, null for NA
    const s = bare(url);
    if (/^[\\/]{2}/.test(s)) return /^https?$/.test(o.scheme_relative_handling) ? [{ s: o.scheme_relative_handling + ':' + s, added: false, rel: true }] : [null];
    const own = parse(s) ? { s, added: false } : null;
    if (o.scheme_policy !== 'infer') return [own];
    if (own && /^[a-z][a-z0-9+.-]*:/i.test(s) && !/^[^:/?#]+:\d+(?:[/?#]|$)/.test(s)) return [own];
    const h = parse('http://' + s) ? { s: 'http://' + s, added: true } : null;
    if (!own && /^[a-z0-9-]+(\.[a-z0-9-]+)*\.[a-z]{2,}(?=[/?#]|$)/i.test(s) && h) return [h];
    T.add('infer-what'); return [h, own];
  }
  return function expect(url, opts) {
    const o = full(opts), T = new Set(), out = [];
    for (const r of read(url, o, T)) {
      if (!r) { out.push(null); continue; }
      const u = parse(r.s); if (!u) { out.push(null); continue; }
      const scheme = u.protocol.slice(0, -1), web = WEB.includes(scheme), http = HTTP.includes(scheme);
      if (o.scheme_acceptance === 'web' && !web) { out.push(null); continue; }
      const m = r.s.match(/^[a-z][a-z0-9+.-]*:[\\/]*([^\\/?#]*)/i), auth = m && u.host ? m[1] : '', login = auth.includes('@');
      if (login && o.credential_handling === 'reject') { if (u.username || u.password) { out.push(null); continue; } T.add('empty-login'); out.push(null); }
      const reach = http || (web && o.scheme_acceptance === 'web'); // [35]
      const raw = (auth.slice(auth.lastIndexOf('@') + 1).match(/:(\d+)$/) || [])[1];
      let port = o.port_handling === 'keep' ? (raw === undefined ? null : Number(raw)) : o.port_handling === 'strip_default' ? (u.port === '' ? null : Number(u.port)) : null;
      let sch = [scheme];
      if (http) {
        if (o.protocol_handling === 'http' || o.protocol_handling === 'https') sch = [o.protocol_handling === 'https' && !opts.protocol_handling && scheme === 'http' && port !== null ? 'http' : o.protocol_handling]; // [17]
        if (o.protocol_handling === 'strip' || (o.protocol_handling === 'none' && r.added)) sch = [null];
      }
      const e = { scheme: sch, host: [u.hostname], port, path: [u.pathname], query: { list: [u.search.slice(1) || null] }, given: scheme };
      if (reach) {
        if (scheme !== 'ftps') e.host = hosts(u.hostname, o, T);
        e.path = paths(u.pathname, o, T); e.query = queries(u.search.slice(1), o, T);
      } else {
        const list = uniq([u.pathname, ...paths(u.pathname, { ...o, trailing_slash_handling: 'none', index_page_handling: 'keep' }, new Set())]);
        if (list.length > 1) { T.add('other-scheme'); e.path = list; }
        if (!web && u.hostname !== u.hostname.toLowerCase()) { T.add('other-scheme'); e.host = [u.hostname, u.hostname.toLowerCase()]; }
      }
      e.loose = (o.case_handling === 'lower' || o.case_handling === 'upper') || o.path_encoding !== 'keep';
      out.push(e);
    }
    return { readings: out, topics: [...T], o, url };
  };
}

// The parts of an answer. Text that the parser would drop or read otherwise counts as another meaning.
export function parts(text, given) {
  const m = text.match(/^(?:([A-Za-z][A-Za-z0-9+.-]*):)?(\/\/)?/), hasScheme = m[1] !== undefined && (m[2] !== undefined || !/^\d/.test(text.slice(m[0].length)));
  const u = parse(hasScheme ? text : given + '://' + text.replace(/^\/\//, '')); if (!u) return null;
  const rest = hasScheme ? text.slice(m[0].length) : text, auth = rest.split(/[\\/?#]/)[0], port = (auth.match(/:(\d+)$/) || [])[1];
  return { scheme: hasScheme ? m[1] : null, host: u.hostname, port: port === undefined ? null : Number(port), path: u.pathname, query: u.search.slice(1) || null,
    extra: (u.username || u.password || auth.includes('@') ? 'login ' : '') + (text.includes('#') ? 'fragment ' : '') + (/^[\0-\x20]|[\0-\x20]$|[\t\n\r]/.test(text) ? 'blank ' : '') };
}
const same = (a, b) => (a || '/') === (b || '/');
const sorted = q => q === null ? '' : q.split('&').sort().join('&');
const orders = q => { const g = {}; for (const t of (q || '').split('&')) (g[t.split('=')[0]] ??= []).push(t); return JSON.stringify(Object.entries(g).sort()); };
export function verdict(x, answer) {
  const why = [];
  const okNA = x.readings.some(r => r === null), rs = x.readings.filter(Boolean);
  if (answer === null) return okNA ? { v: x.readings.length > 1 ? 'undecided' : 'agree', why } : { v: 'differs', why: ['NA'] };
  if (typeof answer !== 'string') return { v: 'failed', why: ['no text'] };
  if (!rs.length) return { v: 'differs', why: ['expected NA'] };
  let best = null;
  for (const e of rs) {
    const a = parts(answer, e.given), w = []; if (!a) { best ??= ['unreadable']; continue; }
    if (!e.scheme.includes(a.scheme)) w.push('scheme'); if (!e.host.includes(a.host)) w.push('host'); if (a.port !== e.port) w.push('port');
    const n = e.loose ? s => hex(plain(s)) : s => s, np = s => { try { return n(new URL('http://h' + s).pathname); } catch { return n(s); } };
    if (!e.path.some(p => same(np(p), n(a.path)) || same(p, a.path))) w.push('path');
    if (!e.query.any && !e.query.list.some(q => q === a.query || (e.query.loose && sorted(q) === sorted(a.query) && orders(q) === orders(a.query)))) w.push('query');
    if (a.extra) w.push(a.extra.trim()); if (!best || w.length < best.length) best = w; if (!w.length) break;
  }
  if (best.length) return { v: 'differs', why: best };
  const s = spelling(x, answer); if (s.length) return { v: 'spelling', why: s };
  return { v: x.topics.length ? 'undecided' : 'agree', why };
}
function spelling(x, a) {
  const o = x.o, w = [], body = a.replace(/^[a-z][a-z0-9+.-]*:\/\//i, ''), host = body.split(/[/?#]/)[0].replace(/:\d+$/, ''), path = body.slice(body.split(/[/?#]/)[0].length).split('?')[0];
  if (!x.readings.some(e => e && ['http', 'https'].includes(e.given))) return w;
  if (/^[A-Z]/.test(a.match(/^([a-z]+):\/\//i)?.[1] || '')) w.push('scheme case'); if (a.endsWith('?')) w.push('bare ?');
  if (o.trailing_slash_handling === 'strip' && path.endsWith('/')) w.push('slash at the end'); if (o.trailing_slash_handling === 'add' && !path.endsWith('/')) w.push('no slash at the end');
  const uni = domainToUnicode(domainToASCII(host)), shows = /[^\0-\x7f]/;
  if (o.host_encoding === 'unicode') { if (uni && uni !== host && domainToASCII(uni) === domainToASCII(host) && !/xn--/.test(uni)) w.push('host not readable'); } else if (shows.test(host)) w.push('host not xn--');
  if (o.path_encoding === 'encode' && shows.test(path)) w.push('path not escaped');
  if (o.path_encoding === 'decode' && plain(path) !== path) w.push('path not readable');
  return w;
}
