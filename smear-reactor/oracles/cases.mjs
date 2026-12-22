// What the scripts beside this file share. A case is a name and a function that throws where it
// fails. `runCases` prints one line for each and the number of them, and the process then exits
// with 1 if any failed, or if there was none.

import { request } from 'node:http';
import { createServer } from 'node:net';
import { setTimeout as sleep } from 'node:timers/promises';

export { sleep };

/** How long one case may take. */
const CASE_MS = 30_000;

/** `promise`, or an error that names `what` once `ms` have passed. */
export async function within(what, ms, promise) {
  let timer;
  const late = new Promise((_, reject) => {
    timer = setTimeout(() => reject(new Error(`no ${what} within ${ms} ms`)), ms);
  });
  try {
    return await Promise.race([promise, late]);
  } finally {
    clearTimeout(timer);
  }
}

/** Asks `holds` until it answers true, for `ms` at most. */
export async function until(what, ms, holds) {
  const end = Date.now() + ms;
  while (!(await holds())) {
    if (Date.now() > end) throw new Error(`${what}: not within ${ms} ms`);
    await sleep(20);
  }
}

/** Prints the line of one case. */
export function report(name, error) {
  const why = error && String(error.message ?? error).replaceAll('\n', ' ');
  console.log(error ? `not ok - ${name}: ${why}` : `ok - ${name}`);
}

/** Prints the number of cases, and ends the process. */
export function finish(count, failed) {
  console.log(`cases: ${count}`);
  // Sockets that a failed case left open would keep the process for ever.
  process.stdout.write('', () => process.exit(failed > 0 || count === 0 ? 1 : 0));
}

/** Runs `cases`, each `[name, function]`, one after another. */
export async function runCases(cases) {
  let failed = 0;
  for (const [name, run] of cases) {
    try {
      await within('end of the case', CASE_MS, run());
      report(name);
    } catch (error) {
      failed += 1;
      report(name, error);
    }
  }
  finish(cases.length, failed);
}

/** The URL that `run.sh` gives. */
export function serverUrl() {
  const url = process.argv[2];
  if (!url) throw new Error('run this by run.sh, which gives the URL of the server');
  return url;
}

/** Asks `query` over HTTP, and answers with the `data` of the result. */
export async function ask(url, query) {
  const response = await fetch(url, {
    method: 'POST',
    headers: { 'content-type': 'application/json' },
    body: JSON.stringify({ query }),
    signal: AbortSignal.timeout(5_000),
  });
  const result = await response.json();
  if (response.status !== 200 || result.errors) {
    throw new Error(`${query}: ${response.status} ${JSON.stringify(result)}`);
  }
  return result.data;
}

/** A port that nothing listens on. */
export function freePort() {
  return new Promise((resolve, reject) => {
    const server = createServer();
    server.on('error', reject);
    server.listen(0, '127.0.0.1', () => {
      const { port } = server.address();
      server.close(() => resolve(port));
    });
  });
}

/** Whether the server at `url` answers, over a connection that is closed behind the answer. */
export function answers(url) {
  return new Promise((resolve) => {
    const body = JSON.stringify({ query: '{ hello }' });
    const probe = request(url, {
      method: 'POST',
      agent: false,
      timeout: 1_000,
      headers: { 'content-type': 'application/json', 'content-length': Buffer.byteLength(body) },
    });
    probe.on('response', (response) => {
      response.resume();
      resolve(response.statusCode === 200);
    });
    probe.on('timeout', () => probe.destroy());
    probe.on('error', () => resolve(false));
    probe.on('close', () => resolve(false));
    probe.end(body);
  });
}
