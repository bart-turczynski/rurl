// selftest.mjs PSL: wrong answers that the judge must notice, and right ones that it must let pass
import { judge, verdict, joined } from './judge.mjs';
import { load } from './psl.mjs';
const expect = judge(load(process.argv[2])); let bad = 0;
const one = (want, u, answer, opts) => { const v = verdict(expect(u, opts), answer).v; if (v !== want) { bad++; console.log('WRONG', v, 'not', want, JSON.stringify([u, answer, opts])); } };
const join = (want, us, answer, opts) => { const r = joined(us.map(u => { const e = expect(u, opts); return { u, e, v: verdict(e, answer) }; })), got = r.wrong.length ? 'unannounced' : r.silent.length ? 'silent' : 'announced'; if (got !== want) { bad++; console.log('WRONG', got, 'not', want, JSON.stringify([us, answer, opts])); } };
const R = { url_standard: 'rfc3986' }, infer = { ...R, scheme_policy: 'infer', scheme_acceptance: 'web' };
join('unannounced', ['tel:123', 'tel:124'], 'http://tel', infer);
one('differs', '//a/p', 'a/p', { ...R, protocol_handling: 'none' }); one('agree', '//a/p', 'http://a/p', { ...R, protocol_handling: 'none' });
one('differs', '/a', 'http://b/a', R); one('differs', '/a', '//b/a', R); one('undecided', '/a', '/a', R); one('differs', 'a?x', 'a', { ...R, query_handling: 'keep' });
one('differs', 'https://%E2%84%AA.com/', 'https://k.com/', R); join('unannounced', ['https://%E2%84%AA.com/', 'https://k.com/'], 'https://k.com/', R);
one('differs', 'https://a/', 'https://www.a/', { www_handling: 'strip' }); one('undecided', 'https://www.a/', 'https://a/', { www_handling: 'strip' }); one('differs', 'https://www.a/', 'https://a/', { www_handling: 'add' });
one('agree', 'https://a/é', 'https://a/é', {}); one('differs', 'https://a/%C3%A9', 'https://a/é', {}); one('differs', 'https://a/é', 'https://a/%C3%A9', {}); one('agree', 'https://a/%C3%A9', 'https://a/%C3%A9', {});
join('unannounced', ['https://a/é', 'https://a/%C3%A9'], 'https://a/é', {}); join('announced', ['https://a/é', 'https://a/%C3%A9'], 'https://a/é', { path_encoding: 'decode' });
one('differs', 'https://a/?a=1', 'https://a/', { query_handling: 'allow', params_keep: 'a', params_drop: 'a' }); one('agree', 'https://a/?a=1', 'https://a/?a=1', { query_handling: 'allow', params_keep: 'a', params_drop: 'a' });
join('unannounced', ['https://a/?utm_other=1&fbclid=2', 'https://a/?utm_other=1', 'https://a/?fbclid=2'], 'https://a/?utm_other=1', { query_handling: 'filter' });
one('spelling', 'https://a:080/', 'https://a:80/', { port_handling: 'keep' }); one('agree', 'https://a:080/', 'https://a:080/', { port_handling: 'keep' }); one('agree', 'ssh://a.com:080/', 'ssh://a.com:080/', { port_handling: 'strip_default' }); one('spelling', 'https:/a?', 'https:/a?', { ...R, query_handling: 'keep' });
one('differs', 'https://a/?A=1&A=2&b', 'https://a/?A=2&A=1&b', { ...R, query_handling: 'keep', sort_params: true }); one('differs', 'data:a/b', 'data:/b', {});
join('announced', ['https://a.com/x', 'https://www.a.com/x', 'https://a.com/x/'], 'https://a.com/x', { profile: 'seo' }); join('unannounced', ['https://a.com/x', 'https://b.com/x'], 'https://a.com/x', {});
// #163, #164, #165
one('agree', 'tel:123', null, infer); one('agree', 'example.com:8080/a', null, infer); one('differs', 'example.com:8080/a', 'http://example.com/a', infer); one('agree', 'example.com:8080/a', 'example.com:8080/a', { ...R, scheme_policy: 'infer' });
const strip = { ...R, protocol_handling: 'strip' }; one('agree', 'https:example.com/a', 'https:example.com/a', strip); one('differs', 'https:example.com/a', 'example.com/a', strip); one('agree', 'https://example.com/a', 'example.com/a', strip);
one('undecided', '///p', 'http:///p', strip); join('unannounced', ['https:example.com/a', 'https://example.com/a'], 'example.com/a', strip); join('unannounced', ['//a.com/p', 'a.com/p'], 'a.com/p', { ...R, protocol_handling: 'none' });
for (const r of [{}, R]) { join('announced', ['https://tel:123/a', 'tel:123/a'], 'tel:123/a', { ...r, protocol_handling: 'strip', port_handling: 'keep' }); join('unannounced', ['https://tel:124/a', 'tel:123/a'], 'tel:123/a', { ...r, protocol_handling: 'strip', port_handling: 'keep' }); }
// #167: the case changes inside the escape, and the escape stays
const low = { case_handling: 'lower' }, up = { case_handling: 'upper' }; one('agree', 'https://a/%41', 'https://a/%61', low); for (const x of ['%41', 'a', 'A']) one('differs', 'https://a/%41', 'https://a/' + x, low); one('differs', 'https://a/A', 'https://a/%61', low);
one('agree', 'https://a/%6a', 'HTTPS://A/%4A', up); one('agree', 'https://a/%2541%', 'https://a/%2541%', low); one('agree', 'https://a/%41', 'https://a/a', { ...low, path_encoding: 'decode' }); join('unannounced', ['https://a/A', 'https://a/%41'], 'https://a/a', low);
one('agree', 'ssh://a/B', 'ssh://a/B', low); one('differs', 'ssh://a/B', 'ssh://a/b', low); one('differs', 'ftp://a/B', 'ftp://a/B', low); one('undecided', 'file:///B', 'file:///B', low);
// #153: "encode" is the standard's spelling
const enc = { path_encoding: 'encode' }; one('agree', 'https://a/ü^|[', 'https://a/%C3%BC%5E|[', enc); one('differs', 'https://a/|', 'https://a/%7C', enc); one('spelling', 'https://a/^', 'https://a/^', enc); one('differs', 'https://a/%c3%bc', 'https://a/%C3%BC', enc);
join('announced', ['https://a/ü', 'https://a/%C3%BC'], 'https://a/%C3%BC', enc); join('unannounced', ['https://a/%c3%bc', 'https://a/%C3%BC'], 'https://a/%C3%BC', enc);
// #160: the host in its normal form for every scheme
one('agree', 'ssh://EX%41MPLE.com/', 'ssh://example.com/', R); one('spelling', 'ssh://EXAMPLE.com/', 'ssh://EXAMPLE.com/', R); one('spelling', 'ftp://ex%61mple.com/', 'ftp://ex%61mple.com/', R); one('spelling', 'https://A.com/', 'A.com/', strip); one('spelling', 'ssh://a.com/', 'SSH://a.com/', R);
// The review of these rules
const keepPort = { protocol_handling: 'strip', port_handling: 'keep' }; join('unannounced', ['https://tel:123/a', 'tel:123/x/../a'], 'tel:123/x/../a', keepPort); join('announced', ['https://tel:123/a?b', 'tel:123/a?b'], 'tel:123/a?b', { ...keepPort, query_handling: 'keep' });
const idna = { ...R, host_encoding: 'idna' }; one('differs', 'ssh://b%C3%BCcher.de/', 'ssh://xn--bcher-kva.de/', idna); one('agree', 'ssh://b%c3%BCcher.de/', 'ssh://b%C3%BCcher.de/', idna); join('unannounced', ['ssh://b%C3%BCcher.de/', 'ssh://xn--bcher-kva.de/'], 'ssh://xn--bcher-kva.de/', idna); one('undecided', 'https://b%C3%BCcher.de/', 'https://xn--bcher-kva.de/', idna);
one('spelling', 'tel:123', 'TEL:123', R); one('spelling', 'https:example.com/a', 'HTTPS:example.com/a', strip); one('spelling', 'https://@example.com/a', 'EXAMPLE.com/a', { ...strip, credential_handling: 'reject' });
one('spelling', 'ftp://a/a^b', 'ftp://a/a^b', enc); one('agree', 'ftp://a/a^b', 'ftp://a/a%5Eb', enc); one('spelling', 'ftp://a/%C3%89', 'ftp://a/é', low); one('agree', 'ftp://a/%C3%89', 'ftp://a/%C3%A9', low);
for (const x of ['C:/index.html', 'c:/index.html']) one('undecided', 'file:///C:/index.html', 'file:///' + x, { ...low, scheme_acceptance: 'web' });
console.log(bad ? bad + ' wrong' : 'all as they should be'); process.exitCode = bad ? 1 : 0;
