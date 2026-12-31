// tools-cases.mjs OUT SEED: the hand-written URLs, and generated ones with several features and their near twins; and rurl's options as sets
import { execFileSync } from 'node:child_process';
import { readFileSync, writeFileSync } from 'node:fs';
import { SETTINGS } from './tools.mjs';
const [out, seed] = process.argv.slice(2), read = d => JSON.parse(readFileSync(d + '/urls.json', 'utf8'));
execFileSync(process.execPath, ['generate.mjs', out + '/h', seed, 'hand']); execFileSync(process.execPath, ['generate.mjs', out + '/p', seed, 'pairs', '0', '1', '5']);
const half = /[\ud800-\udfff](?![\udc00-\udfff])/; // none is made; a lone half could not pass through all five languages
const urls = [...new Set([...read(out + '/h'), ...read(out + '/p')])].filter(u => !/[\ud800-\udbff](?![\udc00-\udfff])/.test(u)); if (urls.some(u => half.test(u) && !/[\udc00-\udfff]/.test(u))) throw new Error('half');
writeFileSync(out + '/urls.json', JSON.stringify(urls)); writeFileSync(out + '/settings.json', JSON.stringify(SETTINGS));
writeFileSync(out + '/sets.jsonl', SETTINGS.map(s => JSON.stringify({ id: s.id, opts: s.rurl, urls: urls.map((_, i) => i) })).join('\n') + '\n'); console.log(urls.length, 'URLs');
