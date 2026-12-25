// graphql-sse's client against the server, in distinct connections mode.

import assert from 'node:assert/strict';

import { createClient } from 'graphql-sse';

import { ask, runCases, serverUrl, until, within } from './cases.mjs';

const url = serverUrl();

/** Subscribes `query`: its results so far, how it ends, and how to let go of it. */
function subscribe(query, headers = {}) {
  const client = createClient({ url, headers, retryAttempts: 0 });
  const values = [];
  let first;
  let stop;
  const began = new Promise((resolve) => (first = resolve));
  const ended = new Promise((resolve) => {
    stop = client.subscribe(
      { query },
      {
        next: (value) => {
          values.push(value);
          first();
        },
        error: (error) => resolve({ error }),
        complete: () => resolve({ complete: true }),
      },
    );
  });
  return { values, began, ended, stop: () => stop() };
}

/** The results of `query`, whose stream ends by itself. */
async function results(query) {
  const operation = subscribe(query);
  const end = await within(`end of ${query}`, 5_000, operation.ended);
  assert.deepEqual(end, { complete: true });
  return operation.values;
}

const sources = async () => (await ask(url, '{ sources }')).sources;

await runCases([
  [
    'a query is one next, then the end',
    async () => {
      assert.deepEqual(await results('{ hello }'), [{ data: { hello: 'world' } }]);
    },
  ],
  [
    'count(to: 3) is 1, 2, 3, then the end',
    async () => {
      assert.deepEqual(await results('subscription { count(to: 3) }'), [
        { data: { count: 1 } },
        { data: { count: 2 } },
        { data: { count: 3 } },
      ]);
    },
  ],
  [
    'a subscription let go after its first value ends its source',
    async () => {
      await until('no source at the start', 2_000, async () => (await sources()) === 0);
      const operation = subscribe('subscription { count(to: 1000000, ms: 100) }');
      await within('first value', 5_000, operation.began);
      assert.equal(await sources(), 1);
      operation.stop();
      await until('sources back at 0', 2_000, async () => (await sources()) === 0);
    },
  ],
  [
    'an operation that does not validate is one result of errors',
    async () => {
      const values = await results('{ nothing }');
      assert.equal(values.length, 1, JSON.stringify(values));
      assert.ok(values[0].errors?.length > 0, JSON.stringify(values));
      assert.ok(!('data' in values[0]), JSON.stringify(values));
    },
  ],
  [
    'a request with `deny` is answered 403',
    async () => {
      const operation = subscribe('{ hello }', { authorization: 'deny' });
      const end = await within('an error', 5_000, operation.ended);
      assert.equal(end.error?.response?.status, 403, String(end.error));
      assert.deepEqual(operation.values, []);
    },
  ],
]);
