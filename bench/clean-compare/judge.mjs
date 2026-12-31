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
const eachWord = (s, f) => s.replace(/(?:%[c-f][0-9a-f](?:%[89ab][0-9a-f]){1,3}|[A-Za-z])+/gi, x => { try { return encodeURI(f(decodeURIComponent(x))); } catch { return x; } });
const parse = s => { try { return new URL(s); } catch { return null; } };
// The text the URL parser reads (W 4.4): no controls or spaces at the ends, no tabs and line breaks
const bare = s => s.replace(/^[\0-\x20]+|[\0-\x20]+$/g, '').replace(/[\t\n\r]/g, '');
// The reading of RFC 3986 (section 3 and appendix A) in the shape of Node's URL, normalized as sections 6.2.2 and 5.2.4 say
const dots = p => { const out = []; let rest = p; while (rest) { // 5.2.4, A to E
  if (/^\.\.?\//.test(rest)) rest = rest.replace(/^\.\.?\//, ''); else if (/^\/\.(\/|$)/.test(rest)) rest = rest.replace(/^\/\.(\/|$)/, '/');
  else if (/^\/\.\.(\/|$)/.test(rest)) { rest = rest.replace(/^\/\.\.(\/|$)/, '/'); out.pop(); } else if (/^\.\.?$/.test(rest)) rest = '';
  else { const m = rest.match(/^\/?[^/]*/)[0]; out.push(m); rest = rest.slice(m.length); } } return out.join(''); };
// `map` reads escaped letters as a browser does. RFC 3986 doesn't, so only "unicode" and "idna" ask for it
export const hostKey = (h, map) => { if (h.startsWith('[')) return parse('http://' + h)?.hostname ?? h; const l = plain(h).toLowerCase(); if (!l.includes('%')) return l; if (!map) return hex(l); try { const d = decodeURIComponent(l); return /[\0-,/:-`{-\x7f]/.test(d) ? l : domainToASCII(d) || l; } catch { return l; } };
export function rfc(s, map) {
  const P = "(?:[A-Za-z0-9\\-._~!$&'()*+,;=:@]|%[0-9A-Fa-f]{2})", N = P.replace(':@', ''), m = s.match(/^(?:([^:/?#]+):)?(?:\/\/([^/?#]*))?([^?#]*)(?:\?([^#]*))?(?:#(.*))?$/s);
  if (!m) return null; const [, scheme, auth, path, query, frag] = m, ok = (t, re) => t === undefined || new RegExp('^(?:' + re + ')*$').test(t);
  if (scheme !== undefined && !/^[A-Za-z][A-Za-z0-9+.-]*$/.test(scheme)) return null;
  if (!ok(path, P + '|/') || !ok(query, P + '|[/?]') || !ok(frag, P + '|[/?]')) return null;
  let host = '', port, user;
  if (auth !== undefined) { const a = auth.match(/^(?:(.*)@)?(\[[^\]]*\]|[^:@[\]]*)(?::([0-9]*))?$/s); if (!a || !ok(a[1], N + '|:')) return null;
    [, user, host, port] = a; if (host.startsWith('[') ? !parse('http://' + host) : !ok(host, N)) return null; if (Number(port || 0) > 2147483647) return null; }
  const given = (scheme ?? 'http').toLowerCase(), usual = { http: 80, https: 443, ftp: 21 }[given], abs = scheme !== undefined || auth !== undefined;
  return { protocol: given + ':', scheme, auth, hostname: hostKey(host, map), host, username: user || '', password: '', port: !port || Number(port) === usual ? '' : String(Number(port)),
    pathname: abs ? dots(hex(plain(path))) : path, search: query === undefined ? '' : '?' + query, reference: scheme === undefined && auth === undefined };
}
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
    if (host.startsWith('[') || (/^\d+(\.\d+){3}$/.test(host) && host.split('.').every(x => x < 256)) || !host) return [host];
    if (/^\.+$/.test(host)) { T.add('final-dot'); return /^(add|if_no_subdomain)$/.test(o.www_handling) ? [host, 'www.' + host] : [host]; }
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
      if (!p.suffix) { T.add('unknown-suffix'); return o.www_handling === 'strip' ? [h, h.replace(/^www\d*\./, ''), h.replace(/^(www\d*\.)+/, '')] : [h, isW(h) ? h.replace(/^www\d*\./, 'www.') : 'www.' + h]; }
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
    if (o.path_encoding === 'decode') list = list.map(x => eachText(plain(x), c => c)); // text outside ASCII reads back in the browser's spelling
    list = uniq(list.flatMap(x => ends(x, o, T)));
    if (o.case_handling === 'lower' || o.case_handling === 'upper') {
      const f = o.case_handling === 'lower' ? c => c.toLowerCase() : c => c.toUpperCase(); let odd = false;
      const inside = x => x.replace(/%(4[1-9A-F]|5[0-9A]|6[1-9A-F]|7[0-9A])/gi, (_, h) => '%' + f(String.fromCharCode(parseInt(h, 16))).charCodeAt(0).toString(16).toUpperCase()); // [49]
      const one = c => { if (c.codePointAt(0) > 127 && ([...f(c)].length > 1 || /[ßİıſςΣ]/u.test(c) || [...c.toUpperCase()].length > 1)) odd = true; return f(c); };
      const simple = c => [...f(c)].length > 1 ? c : f(c), ascii = s => s.replace(/%[0-9A-F]{2}|[A-Za-z]/gi, x => x[0] === '%' ? x : f(x));
      const a = list.map(x => eachText(ascii(inside(x)), one));
      if (odd) { T.add('odd-case'); list = uniq([...a, ...list.map(x => eachText(ascii(inside(x)), simple)), ...list.map(x => ascii(inside(x))), ...list.map(x => eachWord(ascii(inside(x)), f)), ...list.flatMap(x => ends(eachText(ascii(inside(x)), one), o, T))]); } else list = a;
    }
    return list; // "encode" is the standard's own spelling, so there is nothing to add [24]
  }
  function queries(q, o, T) { // [26]-[34]; q without "?", as the standard writes it
    if (o.query_handling === 'drop' || !q) return { list: [null] };
    const cs = o.params_case_sensitive, K = [].concat(o.params_keep || []).map(x => glob(x, cs)), D = [].concat(o.params_drop || []).map(x => glob(x, cs));
    const known = [glob('utm_source', cs), glob('gclid', cs)], maybe = /^(utm_?.*|.*clid|gclsrc|_?g[abc].*|_gl|w?braid|gad_.*|mc_.*|fb.*|hsa_.*|_hs.*|srsltid|igsh.*|mkt_.*)$/i;
    const dec = s => { try { return decodeURIComponent(s.replace(/\+/g, ' ')); } catch { return unescape(s); } };
    const choose = name => { // true: stays
      const k = K.some(r => r.test(name)), d = D.some(r => r.test(name));
      if (o.query_handling === 'keep') return [true, k];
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
    let list = [[]]; for (const c of options) { list = list.flatMap(x => c.map(y => y === null ? x : [...x, y])); if (list.length > 4096) { T.add('unchecked'); return { any: true }; } }
    const name = t => t.split('=')[0]; let loose = false;
    if (o.sort_params) {
      loose = list.some(x => x.some(t => !/^[a-z0-9]*$/.test(name(t))) && new Set(x.map(name)).size > 1); if (loose) T.add('sort-order');
      list = list.map(x => x.map((t, i) => [t, i]).sort((a, b) => name(a[0]) < name(b[0]) ? -1 : name(a[0]) > name(b[0]) ? 1 : a[1] - b[1]).map(y => y[0]));
    }
    return { list: uniq(list.map(x => x.length ? x.join('&') || null : null)), loose };
  }
  function read(url, o, T) { // [1]-[4]: every reading that is possible, null for NA
    if (o.url_standard === 'rfc3986') {
      const own = rfc(url) ? { s: url, added: false } : null; if (url !== bare(url)) { T.add('blank'); return [own, ...(rfc(bare(url)) ? [{ s: bare(url), added: false }] : [])]; }
      if (/^\/\//.test(url)) return o.scheme_relative_handling === 'error' ? [null] : own ? [{ s: (/^https?$/.test(o.scheme_relative_handling) ? o.scheme_relative_handling : 'http') + ':' + url, added: false, rel: true }] : [null];
      if (own && !rfc(url).reference) return [own]; // example.com:8080 and tel:123 too [50]
      if (o.scheme_policy === 'infer') { if (/^[a-z0-9-]+(\.[a-z0-9-]+)*\.[a-z]{2,}(?=[/?#]|$)/i.test(url) && rfc('http://' + url)) return [{ s: 'http://' + url, added: true }]; T.add('infer-what'); return [own, rfc('http://' + url) ? { s: 'http://' + url, added: true } : null, null]; }
      T.add('rfc-reference'); return [own, null];
    }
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
      const isRfc = o.url_standard === 'rfc3986', mapped = isRfc && /^(unicode|idna)$/.test(o.host_encoding) && WEB.includes(rfc(r.s)?.protocol.slice(0, -1)), u = isRfc ? rfc(r.s, mapped) : parse(r.s); if (!u) { out.push(null); continue; }
      const scheme = u.protocol.slice(0, -1), web = WEB.includes(scheme), http = HTTP.includes(scheme);
      if (o.scheme_acceptance === 'web' && !web) { out.push(null); continue; }
      if (isRfc && !u.host && (u.auth !== undefined || (web && o.scheme_acceptance === 'web'))) { T.add('no-host'); out.push(null); }
      if (isRfc && web && plain(u.host).includes('%')) T.add('encoded-host');
      const m = r.s.match(/^[a-z][a-z0-9+.-]*:[\\/]*([^\\/?#]*)/i), auth = m && u.host ? m[1] : '', login = auth.includes('@');
      if (login && o.credential_handling === 'reject') { if (u.username || u.password) { out.push(null); continue; } T.add('empty-login'); out.push(null); }
      const reach = http || (web && o.scheme_acceptance === 'web'); // [35]
      const raw = (auth.slice(auth.lastIndexOf('@') + 1).match(/:(\d+)$/) || [])[1];
      let port = o.port_handling === 'keep' ? (raw === undefined ? null : raw) : o.port_handling === 'strip_default' ? (u.port === '' ? null : u.port) : null;
      let sch = [scheme];
      if (http) {
        if (o.protocol_handling === 'http' || o.protocol_handling === 'https') sch = [o.protocol_handling === 'https' && !opts.protocol_handling && scheme === 'http' && port !== null ? 'http' : o.protocol_handling]; // [17]
        if ((o.protocol_handling === 'strip' && (u.host || !isRfc)) || (o.protocol_handling === 'none' && r.added)) sch = [null]; // [51]
      }
      let opaque = null;
      if (!u.pathname.startsWith('/') && !u.host && !(isRfc && u.reference)) { // H, "What is lost"
        opaque = u.pathname; const text = /^(data|javascript)$/.test(scheme), address = /^(mailto|sips?|xmpp|acct|im|pres|mid|cid|news)$/.test(scheme);
        if (!text && !address && /^[^\/?#]*@/.test(opaque)) { out.push(null); continue; }
        if (!text && /\/\/[^\/?#]*@/.test(opaque)) { if (o.credential_handling === 'reject') { out.push(null); continue; } opaque = opaque.replace(/\/\/[^\/?#]*@/g, '//'); }
      }
      if (scheme === 'ftps' && !u.host && o.scheme_acceptance === 'web') { T.add('no-host'); out.push(null); }
      const e = { scheme: sch, host: [u.hostname], port, path: [u.pathname], query: { list: [u.search.slice(1) || null] }, given: scheme, reference: isRfc && u.reference, mapped };
      if (e.reference) e.scheme = [null];
      if (e.reference) { e.path = [u.pathname]; e.query = { list: uniq([u.search.slice(1) || null, ...(queries(u.search.slice(1), o, T).list || [])]) }; }
      else if (opaque !== null) e.path = [opaque];
      else if (reach) {
        if (scheme !== 'ftps' || isRfc) e.host = hosts(u.hostname, o, T);
        e.path = paths(u.pathname, o, T);
        if (/^(ftps|file)$/.test(scheme) && /^(lower|upper)$/.test(o.case_handling)) { const l = uniq([...e.path, ...paths(u.pathname, { ...o, case_handling: 'lower_host' }, T)]); if (l.length > 1) T.add('other-scheme'); e.path = l; } // [37]
        if (isRfc && !u.host) { T.add('no-host'); e.path = uniq([...e.path, u.pathname]); } if (isRfc && plain(u.host).includes('%')) e.host = uniq([...e.host, u.hostname]);
        e.query = queries(u.search.slice(1), o, T);
      } else {
        // case_handling: ftp with a host changes, ftps, file, ws and wss are open, all others stay [37]
        const cases = !/^(lower|upper)$/.test(o.case_handling) ? [o.case_handling] : scheme === 'ftp' && u.host ? [o.case_handling] : /^(ftps?|file|wss?)$/.test(scheme) ? [o.case_handling, 'lower_host'] : ['lower_host'];
        const others = { trailing_slash_handling: 'none', index_page_handling: 'keep' }, as = { ...o, ...others, path_encoding: 'keep', path_normalization: null };
        const list = uniq(cases.flatMap(c => [...paths(u.pathname, { ...as, case_handling: c }, new Set()), ...paths(u.pathname, { ...o, ...others, case_handling: c }, new Set())]));
        e.path = list; if (list.length > 1) T.add('other-scheme');
        if (!isRfc && !web && u.hostname !== u.hostname.toLowerCase()) { T.add('other-scheme'); e.host = [u.hostname, u.hostname.toLowerCase()]; }
      }
      if (!isRfc && web && (scheme !== 'ftps' || reach) && opaque === null && o.path_encoding === 'keep' && o.case_handling === 'lower_host') { // [48]
        const at = r.s.search(/[?#]/), head = at < 0 ? r.s : r.s.slice(0, at), from = head.indexOf('/', (head.match(scheme === 'file' ? /^file:[\\/]{0,2}/i : /^[a-z][a-z0-9+.-]*:[\\/]*/i)?.[0] ?? '').length);
        const m = from < 0 ? null : parse(head.slice(0, from) + head.slice(from).replace(/[^\0-\x7f]/gu, c => 'zq' + c.codePointAt(0).toString(16) + 'qz'));
        if (m) e.shown = uniq((reach ? paths(m.pathname, o, new Set()) : [m.pathname]).map(p => letters(p.replace(/zq([0-9a-f]+)qz/g, (_, h) => String.fromCodePoint(parseInt(h, 16))))));
      }
      e.loose = (o.case_handling === 'lower' || o.case_handling === 'upper') || o.path_encoding === 'decode';
      out.push(e);
    }
    return { readings: out, topics: [...T], o, url };
  };
}

// The parts of an answer. Text that the parser would drop or read otherwise counts as another meaning.
export function parts(text, given, hasScheme, standard, map) {
  if (standard === 'rfc3986') { text = text.replace(/[^\0-\x7f]+/gu, x => encodeURIComponent(x)); const u = rfc(hasScheme ? text : given + '://' + text, map); if (!u || (hasScheme && u.scheme === undefined)) return null; const p = u.auth?.match(/:(\d+)$/)?.[1];
    return { scheme: hasScheme ? u.scheme.toLowerCase() : null, host: u.hostname, port: p === undefined ? null : p, path: u.pathname, query: u.search.slice(1) || null, extra: (u.auth?.includes('@') ? 'login ' : '') + (text.includes('#') ? 'fragment ' : '') }; }
  const m = text.match(/^(?:([A-Za-z][A-Za-z0-9+.-]*):)?(\/\/)?/); if (hasScheme && m[1] === undefined) return null;
  const u = parse(hasScheme ? text : given + '://' + text.replace(/^\/\//, '')); if (!u) return null;
  const rest = hasScheme ? text.slice(m[0].length) : text, auth = hasScheme && !m[2] ? '' : rest.split(/[\\/?#]/)[0], port = (auth.match(/:(\d+)$/) || [])[1];
  return { scheme: hasScheme ? m[1].toLowerCase() : null, host: u.hostname, port: port === undefined ? null : port, path: u.pathname, query: u.search.slice(1) || null,
    extra: (u.username || u.password || auth.includes('@') ? 'login ' : '') + (text.includes('#') ? 'fragment ' : '') + (/^[\0-\x20]|[\0-\x20]$|[\t\n\r]/.test(text) ? 'blank ' : '') };
}
// A reference has neither scheme nor host, and its answer mustn't get one
const reference = (u, text) => u && { scheme: u.scheme ?? null, host: u.auth === undefined ? '' : '//' + u.auth, port: null, path: u.pathname, query: u.search.slice(1) || null, extra: text.includes('#') ? 'fragment ' : '' };
const letters = p => p.match(/[^\0-\x7f]/gu)?.join('') ?? '';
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
    const isRfc = x.o.url_standard === 'rfc3986', ascii = t => rfc(t.replace(/[^\0-\x7f]+/gu, y => encodeURIComponent(y))), a = isRfc && e.reference ? reference(ascii(answer), answer) : parts(answer, e.given, e.scheme[0] !== null, x.o.url_standard, e.mapped), w = []; if (!a) { best ??= ['unreadable']; continue; }
    if (!e.scheme.includes(a.scheme)) w.push('scheme'); if (!e.host.includes(a.host)) w.push('host'); if ((a.port === null) !== (e.port === null) || Number(a.port) !== Number(e.port)) w.push('port');
    const n = e.loose ? hex : s => s, np = s => { if (!s.startsWith('/')) return n(s); try { return n(new URL('http://h' + s).pathname); } catch { return n(s); } };
    if (isRfc) { const f = t => t === null ? null : hex(plain(t)); if (!e.path.some(p => same(hex(plain(p)), f(a.path)))) w.push('path'); if (!e.query.any && !e.query.list.some(q => f(q) === f(a.query) || (e.query.loose && sorted(f(q)) === sorted(f(a.query)) && orders(f(q)) === orders(f(a.query))))) w.push('query'); else if (!e.query.any && !e.query.list.includes(a.query)) w.query = true; }
    const np1 = s => { if (!s.startsWith('/')) return s; try { return new URL('http://h' + s).pathname; } catch { return s; } };
    if (!isRfc && !e.path.some(p => same(p, a.path) || same(np1(p), a.path))) { if (e.loose && e.path.some(p => same(np(p), n(a.path)))) w.escapes = true; else w.push('path'); }
    if (!isRfc && !e.query.any && !e.query.list.some(q => q === a.query || (e.query.loose && sorted(q) === sorted(a.query) && orders(q) === orders(a.query)))) w.push('query');
    if (e.shown && !w.length && !e.shown.includes(letters(answer.replace(/^([a-z][a-z0-9+.-]*:)?\/\//i, '').replace(/^[^/]*/, '').split('?')[0]))) w.push('readable letters');
    if (a.extra) w.push(a.extra.trim()); if (!best || w.length < best.length || (w.length === best.length && best.escapes && !w.escapes)) best = w; if (!w.length) break;
  }
  if (best.length) return { v: 'differs', why: best };
  if (best.escapes && !x.topics.includes('escape-spelling')) x.topics.push('escape-spelling');
  const s = spelling(x, answer); if (s.length) return { v: 'spelling', why: s };
  if (x.o.url_standard === 'rfc3986' && best.query && !x.topics.includes('escape-spelling')) x.topics.push('escape-spelling');
  return { v: x.topics.length ? 'undecided' : 'agree', why };
}
function spelling(x, a) {
  if (x.o.port_handling === 'keep') { const p = a.split(/[?#]/)[0].match(/^(?:[a-z][a-z0-9+.-]*:)?(?:\/\/)?[^/]*?:(\d+)(?:\/|$)/i)?.[1]; if (p !== undefined && x.readings.every(e => e && e.port !== null && e.port !== p)) return ['port not as written']; }
  if (x.o.url_standard === 'rfc3986') {
    const w = a.endsWith('?') && x.readings.some(e => e && !e.reference && HTTP.includes(e.given)) ? ['bare ?'] : [], rs = x.readings.filter(Boolean), sch = rs.some(e => e.scheme[0] !== null) ? a.match(/^([a-z][a-z0-9+.-]*):/i)?.[1] ?? '' : ''; if (sch !== sch.toLowerCase()) w.push('scheme case');
    // The host is in its normal form for every scheme [53]
    const auth = a.match(/^(?:[a-z][a-z0-9+.-]*:)?\/\/([^/?#]*)/i)?.[1] ?? (rs.every(e => !e.reference && e.scheme[0] === null) ? a.split(/[/?#]/)[0] : ''), host = auth.replace(/^.*@/, '').replace(/:\d*$/, '');
    if (host !== (host.startsWith('[') ? host.toLowerCase() : hex(plain(host).toLowerCase()))) w.push('host not in its normal form'); return w; }
  const shows = /[^\0-\x7f]/, o = x.o, w = [], body = a.replace(/^[a-z][a-z0-9+.-]*:\/\//i, ''), host = (o.case_handling === 'upper' ? t => t.toLowerCase() : t => t)(body.split(/[/?#]/)[0].replace(/:\d+$/, '')), path = body.slice(body.split(/[/?#]/)[0].length).split('?')[0];
  // "encode" names no scheme, and "lower" and "upper" name ftp [24, 37]. An opaque path isn't written anew
  const given = x.readings.filter(Boolean).map(e => e.given), tree = x.readings.some(e => e && e.path[0].startsWith('/')), web = given.some(g => HTTP.includes(g));
  if (((o.path_encoding === 'encode' && tree) || (o.path_encoding === 'keep' && /^(lower|upper)$/.test(o.case_handling) && (web || given.includes('ftp')))) && shows.test(path)) w.push('path not escaped');
  if (o.path_encoding === 'encode' && tree && /[\0-\x20"<>^`{}]/.test(path)) w.push('path not as the standard writes it');
  if (!web) return w;
  const sch = a.match(/^([a-z]+):\/\//i)?.[1] || '', cased = o.case_handling === 'upper' ? sch.toUpperCase() : sch.toLowerCase(); if (sch !== cased) w.push('scheme case'); if (a.endsWith('?')) w.push('bare ?');
  if (o.trailing_slash_handling === 'strip' && path.endsWith('/') && !/^\.+$/.test(host)) w.push('slash at the end'); if (o.trailing_slash_handling === 'add' && !path.endsWith('/')) w.push('no slash at the end');
  const uni = domainToUnicode(domainToASCII(host));
  if (o.host_encoding === 'unicode') { if (uni && uni !== host && domainToASCII(uni) === domainToASCII(host) && !/xn--/.test(uni)) w.push('host not readable'); } else if (shows.test(host)) w.push('host not xn--');
  if (o.path_encoding === 'decode' && plain(path) !== path) w.push('path not readable');
  return w;
}

export const key = e => e === null ? 'NA' : [e.scheme[0], e.host[0], e.port, e.path[0] || '/', e.query.any ? '?' : e.query.list[0], ...(e.shown?.[0] ? ['shows ' + e.shown[0]] : [])].join(' ');
// The main question. URLs that got one answer, each { u, e, v }: with what expect() and verdict() say of it. Two of them were joined
// - as the help says: one clean URL is expected for both, and it isn't NA
// - where the help is silent: the answer is a possible one for each, and for one of them the help leaves more than one open
// - unannounced: else, so also if NA is expected for both
export function joined(members) {
  const way = e => e && JSON.stringify([e.scheme, e.host, Number(e.port), e.path.map(p => p || '/'), e.query.any ? '?' : e.query.list, e.shown ?? ['']]);
  // What is expected: the same for two URLs only if everything that the help leaves open is the same too. :080 and :80 are one port
  const own = m => m.own ??= m.e.readings.every(e => e === null) ? 'NA' : JSON.stringify([...new Set(m.e.readings.map(way))].sort()), fits = m => /^(agree|undecided|spelling)$/.test(m.v.v), classes = new Map(), res = { announced: 0, silent: [], wrong: [] }, seen = new Set();
  for (const m of members) {
    if (seen.has(m.u)) continue; seen.add(m.u);
    const k = own(m) + '|' + m.v.v, first = classes.get(k); if (!first) { classes.set(k, m); continue; }
    if (own(m) === 'NA' && !(m.v.v === 'undecided')) res.wrong.push([first, m]); else res.announced++;
  }
  // "strip" and a port that stays: https://tel:123/a and tel:123/a both give tel:123/a [52]
  const looks = (a, b) => a.e.o.protocol_handling === 'strip' && a.e.readings.every(e => e && e.scheme[0] === null && e.port !== null) && b.e.readings.every(e => e && e.scheme[0] !== null && e.host[0] === '')
    && a.e.readings.some(e => b.e.readings.some(g => texts(e, e.host.map(h => h + ':' + Number(e.port))).some(t => texts(g, g.scheme.map(c => c + ':')).includes(t))));
  const texts = (e, fronts) => fronts.flatMap(f => e.path.flatMap(p => (e.query.list ?? []).map(q => f + p + (q === null ? '' : '?' + q))));
  const list = [...classes.values()];
  for (let i = 1; i < list.length; i++) {
    let silent = null, wrong = null;
    for (const a of list.slice(0, i)) { const b = list[i]; if (own(a) === own(b) && own(a) !== 'NA') continue; if (fits(a) && fits(b) && !(a.v.v === 'undecided' || b.v.v === 'undecided') && (looks(a, b) || looks(b, a))) continue; if (fits(a) && fits(b) && (a.v.v === 'undecided' || b.v.v === 'undecided')) silent ??= [a, b]; else wrong ??= [a, b]; }
    if (wrong) res.wrong.push(wrong); else if (silent) res.silent.push(silent); else res.announced++;
  }
  return res;
}
