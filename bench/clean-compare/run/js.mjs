// js.mjs SETTINGS.json URLS.json OUT: normalize-url
import { readFileSync, appendFileSync, writeFileSync } from 'node:fs';
import normalizeUrl from 'normalize-url';
const [s, u, out] = process.argv.slice(2), urls = JSON.parse(readFileSync(u)); writeFileSync(out, '');
const INDEX = [/^(?:index|default)\.(?:html|htm|xhtml|shtml|php[3-8]?|phtml|aspx?|jsp|jsf|do|cfm|cgi|pl|py)$/i];
for (const x of JSON.parse(readFileSync(s))) if (x.tool === 'normalize-url') {
  const a = { ...x.args }; if (a.removeDirectoryIndex) a.removeDirectoryIndex = INDEX;
  appendFileSync(out, JSON.stringify({ id: x.id, answer: urls.map(v => { try { return normalizeUrl(v, a); } catch (e) { return { refused: String(e.message).slice(0, 80) }; } }) }) + '\n');
}
