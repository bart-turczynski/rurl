// generate.mjs OUT SEED KIND PART PARTS [URLS-PER-SET]: made-up URLs and sets of options. KIND: pairs (each pair of option values on three bases),
// triples (each triple on one base) or hand (all hand-written URLs under a few sets). Writes urls.json and sets.jsonl.
import { writeFileSync, mkdirSync } from 'node:fs';
const [out, seed, kind, part = 0, parts = 1, per = 60] = process.argv.slice(2); let x = Number(seed) * 7919 + 13;
const rnd = () => { x |= 0; x = x + 0x6D2B79F5 | 0; let t = Math.imul(x ^ x >>> 15, 1 | x); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; };
const pick = a => a[Math.floor(rnd() * a.length)];
const F = {
  scheme: ['https://', 'http://', 'HTTP://', 'ftp://', 'file://', 'ftps://', '//', '', 'https:/', 'https:\\\\', 'ssh://'],
  login: ['', 'user@', 'user:pw@', '@', ':@', 'user:p%40w@'],
  host: ['example.com', 'www.example.com', 'WWW.Example.COM', 'www2.example.com', 'www0.example.com', 'wwww.example.com', 'www-1.example.com', 'www.www.example.com', 'www2.www.example.com',
    'blog.example.com', 'www.blog.example.com', 'www3.blog.example.com', 'blog.www.example.com', 'a.b.c.example.com', 'www.a.b.c.example.com', 'm.example.com', 'example.co.uk', 'www.example.co.uk',
    'shop.example.co.uk', 'co.uk', 'www.co.uk', 'www2.co.uk', 'www.www.co.uk', 'www.de', 'www2.com', 'www.www.de', 'a.www.de', 'www.a.www.de', 'github.io', 'user.github.io', 'www.github.io', 'www.user.github.io', 'a.b.github.io',
    'kobe.jp', 'www.kobe.jp', 'x.kobe.jp', 'shop.x.kobe.jp', 'www.x.kobe.jp', 'www.shop.x.kobe.jp', 'city.kobe.jp', 'www.city.kobe.jp', 'a.city.kobe.jp', 'www.ck', 'www.www.ck', 'x.ck', 'shop.x.ck', 'www.shop.x.ck',
    'münchen.de', 'www.münchen.de', 'xn--mnchen-3ya.de', 'www.xn--mnchen-3ya.de', 'MÜNCHEN.de', 'ｗｗｗ.example.com', 'www。example。com', 'ⓦww.example.com', 'faß.de', 'fass.de', 'www.faß.de', 'xn--evil-.com', 'www.xn--evil-.com', 'xn--8i7caa.com', 'xn--8i7caa.example.com',
    'xn--www-.example.com', 'xn--a.com', '%77ww.example.com', 'www.ex%61mple.com', 'www\u00AD.example.com', 'www.\u200Bexample.com', '例え.jp', 'www.例え.jp', 'www.公司.cn', '公司.cn', 'a.公司.cn', 'xn--55qx5d.cn', 'www.xn--55qx5d.cn',
    '127.0.0.1', '0x7f.1', '10.0.0.1', '[::1]', '[2001:DB8::1]', '[::ffff:127.0.0.1]', 'localhost', 'www.localhost', 'intranet', 'www.intranet', 'example.com.', 'www.example.com.', 'www.example.test', 'a.b.example.test', 'www', 'www.', 'www2', 'www.1.com', 'a_b.example.com', 'www._x.example.com', ''],
  port: ['', ':', ':80', ':443', ':8080', ':0443', ':0080', ':21', ':0', ':8443', ':65535'],
  dir: ['', '/a', '/A', '/a//b', '//a', '/a/./b', '/x/../a', '/a/%2e%2E/b', '/%2E/a', '/café', '/caf%C3%A9', '/caf%c3%a9', '/CAFÉ', '/cafe%CC%81', '/~a', '/%7Ea', '/%7ea', '/a%2Fb', '/a%2fb', '/a%5Cb', '/a\\b', '/a b', '/a%20b', '/a+b', '/a%2Bb',
    '/a^b', '/a%5Eb', '/a|b', '/a[1]', "/a'b", '/a"b', '/a%25b', '/a%2541', '/a%252F', '/%41', '/a%', '/a%zz', '/%E9', '/%e9', '/%C3', '/a;b=1', '/a%3Bb=1', '/a:b', '/a%3Ab', '/a@b', '/a%40b', '/a,b', '/a%2Cb', '/a=b', '/a&b', '/a%26b', '/a!b', '/a%21b', '/a$b', '/a*b', '/a(b)', '/a%28b%29',
    '/a\tb', '/ß', '/%C3%9F', '/SS', '/İ', '/ı', '/ΑΣ', '/ǆ', '/a%00b', '/a%0Ab', '/%E2%80%AEa', '/%E2%80%8Ba', '/日本', '/%E6%97%A5%E6%9C%AC', '/%F0%9F%98%80', '/a%3Fb', '/a%23b', '/http://user:pw@b.example/x', '/https://b.example', '/%2e%2e%2fa', '/a..b', '/...', '/a.', '/C:/x', '/C|/x', '/a/index.html/b', '/index.html/b'],
  end: ['', '/', '//', '///', '/.', '/..', '/./', '/index.html', '/INDEX.HTML', '/index.htm', '/index.php', '/index.php3', '/index.php9', '/index.php2', '/default.aspx', '/Default.asp', '/index.xhtml', '/index.cgi', '/index.xml', '/index.js', '/index.json', '/index', '/default', '/default.html', '/index.html/', '/index.html//',
    '//index.html', '/index.html/index.html', '/index.html/default.asp', '/index.html/index.html/', '/index.html/.', '/index.html/..', '/index.html/x/..', '/index%2Ehtml', '/%69ndex.html', '/index.html%20', '/index.html ', '/index.html;v=1', '/index.html%3Fa=1', '/my-index.html', '/a.index.html', '/index.html.bak', '/index.en.html', '/ındex.html', '/%2Findex.html', '%2Findex.html', '%2F', '%2f', '/%20', '/ ', '/x.html', '/x.html/', '/home.html', '/index.pl', '/index.py', '/index.do', '/index.jsf', '/index.shtml', '/index.phtml', '/İndex.html'],
  query: ['', '?', '?id=1', '?id=2', '?ID=1', '?Id=1', '?a=1&b=2', '?b=2&a=1', '?a=1&a=2', '?a=2&a=1', '?a=1&b=3&a=2', '?a=1&&b=2', '?&a=1', '?a=1&', '?&', '?&&', '?a', '?a=', '?a==', '?=', '?=1', '?==', '?a=1=2', '?utm_source=x', '?UTM_Source=x', '?utm_source=x&id=1', '?id=1&utm_source=x', '?id=1&utm_source=x&id=2', '?utm_source&id=1', '?utm_source=&id=1',
    '?gclid=1&a=1', '?gclid=1', '?utm%5Fsource=x&id=1', '?xutm_source=1', '?utm_sources=1&id=1', '?source=1', '?page=2', '?page=2&utm_source=x', '?q=red+shoes', '?q=red%20shoes', '?q=red shoes', '?q=red%2Bshoes', '?q=red%2bshoes', '?q=100%+x', '?q=100%25+x', '?q=%zz+x', '?a+b=1', '?a%20b=1', '?a%2Bb=1', '?size=40,41', '?size=40%2C41', '?to=/b', '?to=%2Fb', '?to=%2fb', '?a=%41', '?a=A', '?%61=1', '?%61=1&a=2',
    '?q=é', '?q=%C3%A9', '?q=%c3%a9', '?q=%E9', '?é=1', '?%C3%A9=1', '?a[]=1&a[]=2', '?a[]=2&a[]=1', '?a%5B%5D=1', '?a.b=1', '?axb=1', '?a.b=1&axb=2', '?a=1;b=2', '?a=1%26b=2', '?a=1&amp;b=2', '?u=http://x.example/?utm_source=1&id=2', '?u=http%3A%2F%2Fx.example%2F%3Futm_source%3D1', '?a=1?b=2', "?q='x'", '?q=%27x%27', '?q="x"', '?q=<x>', '?ref=', '?ref', '?ref=&id=1', '?ref=x&id=1', '?refer=1&ref=2',
    '?z=1&y=2&x=3', '?z=1&x=2&z=0', '?B=1&a=2', '?b=1&B=2', '?a1=1&a=2', '?a-b=1&a=2', '?a_b=1&aa=2', '?id=1 ', '?a%3D1=2', '?a%26b=1', '?a=%00', '?a=%0A', '?a=%', '?%=1&b=2', '?a=b#', '?a=1\t2', '?*=1&a=2', '?q=\\', '?q=^|`', '?q=+', '?q=+&p=+x+', '?a=1&utm_source=2&a=3&gclid=4'],
  frag: ['', '#top', '#', '#?a=1', '#/x', '#a#b', '#:~:text=x'],
};
const keys = Object.keys(F), text = u => keys.map(k => u[k]).join('');
const base = () => { const u = Object.fromEntries(keys.map(k => [k, F[k][0]])); u.host = pick(F.host.slice(0, 30)); if (rnd() < .5) u.host = 'example.com'; u.dir = '/a'; if (rnd() < .3) u.scheme = 'http://'; return u; };
const vary = u => { const k = pick(['scheme', 'login', 'host', 'host', 'host', 'port', 'dir', 'dir', 'dir', 'end', 'end', 'end', 'query', 'query', 'query', 'query', 'frag']); return { ...u, [k]: pick(F[k]) }; };
// By hand: opaque paths and logins inside, blanks around, and what a generator doesn't build
const HAND = ['mailto:jane@example.com?subject=a', 'tel:123', 'javascript:alert(1)//u:p@h', 'data:text/plain,a#b', 'jdbc:postgresql://user:pw@db.example/x', 'view-source:https://user:pw@a.example/', 'user:pw@host.example/x', 'sip:jane:pw@host.example',
  ' https://example.com/a ', '\u00a0https://example.com/a', 'https://example.com/a\n', 'ht\ntps://example.com/a', 'https:example.com/a', 'https:///example.com/a', 'https://example.com\\a\\..\\b', 'http://example.com:99999/', 'http://exa mple.com/', 'http://example.com:80a/', 'http://a@b@example.com/', 'http://[::1', 'http://256.1.1.1/', 'http://1.2.3/',
  '', ' ', 'https://', 'https:', '/a', '?a=1', '#a', 'index.html', 'a/b', 'example', 'localhost:3000', 'example.com:8080/a', 'user@example.com', 'https://example.com?a=1', 'https://example.com#a', 'file:///a/index.html', 'file:///C:/index.html', 'file://localhost/a/', 'file:///a/', 'file:///', 'file:/a//b/'];
for (const k of keys) for (const v of F[k]) { const u = { scheme: 'https://', login: '', host: 'www.example.com', port: '', dir: '/a', end: '', query: '', frag: '' }; u[k] = v; HAND.push(text(u)); if (k === 'port') { u.scheme = 'http://'; HAND.push(text(u)); } if (k === 'end') { u.dir = ''; HAND.push(text(u)); } if (k === 'query') { u.end = '/'; HAND.push(text(u)); } if (k === 'host') for (const s of ['http://', 'ftp://', 'file://', 'ftps://']) { u.scheme = s; HAND.push(text(u)); } }
const O = {
  protocol_handling: ['https', 'http', 'strip', 'none'], www_handling: ['strip', 'add', 'if_no_subdomain'], source: ['private', 'icann'], case_handling: ['lower', 'upper'], trailing_slash_handling: ['strip', 'add'],
  index_page_handling: ['strip'], path_normalization: ['both'], scheme_relative_handling: ['https', 'http', 'error'], subdomain_levels_to_keep: [0, 1, 2], host_encoding: ['unicode', 'idna'], path_encoding: ['decode', 'encode'],
  query_handling: ['filter', 'allow', 'keep'], params_keep: [['id'], ['a*', 'ref'], ['utm_source', 'a.b']], params_drop: [['id'], ['ref*', 'a[]']], params_case_sensitive: [true], sort_params: [true], empty_param_handling: ['drop'],
  decode_plus: [true], port_handling: ['keep', 'strip_default', 'strip_all'], scheme_policy: ['infer'], scheme_acceptance: ['web'], credential_handling: ['reject'],
};
const QUERY = ['params_keep', 'params_drop', 'params_case_sensitive', 'sort_params', 'empty_param_handling', 'decode_plus'];
const dress = (o, b) => { // the query options say nothing without a query, so there it is kept
  const r = { ...b, ...o }; if (!('query_handling' in o) && QUERY.some(k => k in o)) r.query_handling = r.query_handling ?? pick(['filter', 'keep', 'allow']);
  if (r.query_handling === 'allow' && !r.params_keep) r.params_keep = ['id', 'a']; if ('params_drop' in o && !('query_handling' in o)) r.query_handling = 'filter';
  if ('source' in o && !('subdomain_levels_to_keep' in r) && !('www_handling' in r)) r[pick(['subdomain_levels_to_keep', 'www_handling'])] = 1; if (r.www_handling === 1) r.www_handling = 'add'; return r; };
if (process.env.RFC) { delete O.case_handling; delete O.path_normalization; } // under rfc3986 every other value of these two is an error (O)
const BASES = [{}, { profile: 'seo' }, { query_handling: 'keep', port_handling: 'strip_default', scheme_acceptance: 'web' }].map(b => process.env.RFC ? { url_standard: 'rfc3986', ...b } : b);
const values = Object.entries(O).flatMap(([k, v]) => v.map(y => [k, y])), sets = [];
for (const b of BASES) sets.push(b);
if (kind === 'hand') { for (const b of BASES) for (const [k, v] of values) sets.push(dress({ [k]: v }, b)); }
else for (let i = 0; i < values.length; i++) for (let j = i + 1; j < values.length; j++) {
  if (values[i][0] === values[j][0]) continue; const two = Object.fromEntries([values[i], values[j]]);
  if (kind === 'pairs') { for (const b of BASES) sets.push(dress(two, b)); continue; }
  for (let k = j + 1; k < values.length; k++) if (values[k][0] !== values[j][0]) sets.push(dress({ ...two, [values[k][0]]: values[k][1] }, pick(BASES)));
}
const index = new Map(), urls = [], id = s => { if (!index.has(s)) { index.set(s, urls.length); urls.push(s); } return index.get(s); };
mkdirSync(out, { recursive: true }); const lines = [];
sets.forEach((o, n) => {
  const list = []; if (kind === 'hand') HAND.forEach(u => list.push(id(u)));
  else while (list.length < per) { let u = base(); const deep = 1 + Math.floor(rnd() * 5); for (let i = 0; i < deep; i++) u = vary(u); list.push(id(text(u))); for (let i = 0; i < 4; i++) list.push(id(text(vary(u)))); }
  if (n % parts === Number(part)) lines.push(JSON.stringify({ id: n, opts: o, urls: [...new Set(list)] }));
});
writeFileSync(out + '/urls.json', JSON.stringify(urls)); writeFileSync(out + '/sets.jsonl', lines.join('\n') + '\n'); console.log(kind, lines.length, 'sets', urls.length, 'URLs');
