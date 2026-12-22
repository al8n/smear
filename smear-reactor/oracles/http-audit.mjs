// graphql-http's server audits. Every MUST passes. A SHOULD or a MAY that does not is in `ALLOWED`
// with its reason, and each entry of `ALLOWED` fails as it says: a change either way is seen.

import { auditServer } from 'graphql-http';

import { finish, report, serverUrl } from './cases.mjs';

/** The audits of level SHOULD or MAY that the server does not pass: the audit's id, and why. */
const ALLOWED = new Map([]);

const url = serverUrl();
const results = await auditServer({
  url,
  fetchFn: (input, init) => fetch(input, { ...init, signal: AbortSignal.timeout(10_000) }),
});

let failed = 0;
const fail = (name, why) => {
  failed += 1;
  report(name, why);
};
const met = new Set();
for (const result of results) {
  const name = `${result.id} ${result.name}`;
  const reason = ALLOWED.get(result.id);
  if (reason !== undefined) met.add(result.id);
  if (result.status === 'ok') {
    if (reason === undefined) report(name);
    else fail(name, 'it passes, and is listed as one that does not');
  } else if (result.name.startsWith('MUST') || reason === undefined) {
    fail(name, `${result.reason} (${result.response?.status})`);
  } else {
    report(`${name} [allowed: ${reason}]`);
  }
}
for (const id of ALLOWED.keys()) {
  if (!met.has(id)) fail(id, 'it is listed, and there is no such audit');
}
finish(results.length, failed);
