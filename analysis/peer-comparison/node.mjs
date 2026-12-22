// No base, no I/O beyond the supplied JSON case file and stdout.
import { readFileSync } from 'node:fs'

console.log(JSON.stringify({ versions: process.versions, locale: Intl.DateTimeFormat().resolvedOptions().locale }))
if (process.argv[2]) {
  for (const { id, input } of JSON.parse(readFileSync(process.argv[2], 'utf8'))) {
    const row = { id, input, parser: 'node' }
    try {
      const url = new URL(input)
      row.status = 'ok'
      row.raw = Object.fromEntries([
        'protocol', 'username', 'password', 'hostname', 'port',
        'pathname', 'search', 'hash', 'href'
      ].map(key => [key, url[key]]))
    } catch (e) {
      row.status = e.code === 'ERR_INVALID_URL' ? 'reject' : 'adapter_failure'
      row.error = [e.name, e.code, e.message]
    }
    console.log(JSON.stringify(row))
  }
}
