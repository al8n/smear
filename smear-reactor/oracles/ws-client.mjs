// graphql-ws's client against the server, over `ws`. What a client of the library cannot send is
// sent by `ws` alone.

import assert from 'node:assert/strict';

import { createClient } from 'graphql-ws';
import WebSocket from 'ws';

import { ask, runCases, serverUrl, sleep, until, within } from './cases.mjs';

const url = serverUrl();
const socketUrl = url.replace(/^http/, 'ws');
const PROTOCOL = 'graphql-transport-ws';

/** A client that does not try again, and what it was told of its sockets. */
function client(options = {}) {
  const seen = { sockets: [] };
  const made = createClient({
    url: socketUrl,
    webSocketImpl: WebSocket,
    retryAttempts: 0,
    // The socket stays when its last operation ends, so that a case sees what that did alone.
    lazyCloseTimeout: 60_000,
    ...options,
    on: { connected: (socket) => seen.sockets.push(socket), ...options.on },
  });
  return { made, seen };
}

/** Closes what `client` opened. One whose socket was refused has nothing to close. */
async function dispose({ made }) {
  try {
    await made.dispose();
  } catch {
    // The socket is gone already.
  }
}

/** Subscribes `query`: its results so far, how it ends, and how to let go of it. */
function subscribe({ made }, query) {
  const values = [];
  let first;
  let stop;
  const began = new Promise((resolve) => (first = resolve));
  const ended = new Promise((resolve) => {
    stop = made.subscribe(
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

/** The results of `query`, which ends by itself. */
async function results(on, query) {
  const operation = subscribe(on, query);
  const end = await within(`end of ${query}`, 5_000, operation.ended);
  assert.deepEqual(end, { complete: true });
  return operation.values;
}

const counted = (to) => Array.from({ length: to }, (_, i) => ({ data: { count: i + 1 } }));
const sources = async () => (await ask(url, '{ sources }')).sources;
const finished = async () => (await ask(url, '{ finished }')).finished;

/** Sends `operation`, and 100 ms later ends the socket without a word. */
async function abandon(operation) {
  const on = client();
  subscribe(on, operation);
  await until('a socket', 5_000, () => on.seen.sockets.length === 1);
  await sleep(100);
  on.seen.sockets[0].terminate();
  await dispose(on);
}

/** A socket of `ws` alone: whether it opened, its error, and the code it closed with. */
function raw(protocols) {
  const socket = new WebSocket(socketUrl, protocols);
  const seen = { opened: false, error: undefined };
  socket.on('open', () => (seen.opened = true));
  socket.on('error', (error) => (seen.error = error));
  const closed = new Promise((resolve) => socket.on('close', (code) => resolve(code)));
  return { socket, seen, closed };
}

await runCases([
  [
    'a query is one next, then the end',
    async () => {
      const on = client();
      assert.deepEqual(await results(on, '{ hello }'), [{ data: { hello: 'world' } }]);
      await dispose(on);
    },
  ],
  [
    'count(to: 3) is 1, 2, 3, then the end',
    async () => {
      const on = client();
      assert.deepEqual(await results(on, 'subscription { count(to: 3) }'), counted(3));
      await dispose(on);
    },
  ],
  [
    'two subscriptions at once on one socket each have their own values',
    async () => {
      const on = client();
      const [three, five] = await Promise.all([
        results(on, 'subscription { count(to: 3, ms: 30) }'),
        results(on, 'subscription { count(to: 5, ms: 20) }'),
      ]);
      assert.deepEqual(three, counted(3));
      assert.deepEqual(five, counted(5));
      assert.equal(on.seen.sockets.length, 1, 'they had not one socket');
      await dispose(on);
    },
  ],
  [
    'a subscription let go after its first value ends its source',
    async () => {
      await until('no source at the start', 2_000, async () => (await sources()) === 0);
      const on = client();
      const operation = subscribe(on, 'subscription { count(to: 1000000, ms: 100) }');
      await within('first value', 5_000, operation.began);
      assert.equal(await sources(), 1);
      operation.stop();
      await until('sources back at 0', 2_000, async () => (await sources()) === 0);
      await dispose(on);
    },
  ],
  [
    'a client that pings each 100 ms for 1 s gets a pong each',
    async () => {
      let pings = 0;
      let pongs = 0;
      let closed;
      const on = client({
        lazy: false,
        keepAlive: 100,
        onNonLazyError: () => {},
        on: {
          ping: (received) => (pings += received ? 0 : 1),
          pong: (received) => (pongs += received ? 1 : 0),
          closed: (event) => (closed ??= event.code),
        },
      });
      await sleep(1_000);
      assert.equal(closed, undefined, `the socket was closed with ${closed}`);
      // The library sends its next ping once it has the pong of the last.
      assert.ok(pings >= 5, `${pings} pings were sent`);
      assert.ok(pongs >= pings - 1, `${pings} pings had ${pongs} pongs`);
      await dispose(on);
    },
  ],
  [
    'a mutation whose client ends its socket runs to its end',
    async () => {
      const before = await finished();
      await abandon('mutation { slow(ms: 500) }');
      await until('one more has finished', 2_000, async () => (await finished()) === before + 1);
    },
  ],
  [
    'a query whose client ends its socket is dropped',
    async () => {
      const before = await finished();
      await abandon('query { slow(ms: 500) }');
      await sleep(2_000);
      assert.equal(await finished(), before, 'its resolver ran to its end');
    },
  ],
  [
    'an operation that does not validate is an error, and the socket stays',
    async () => {
      const on = client();
      const operation = subscribe(on, '{ nothing }');
      const end = await within('an error', 5_000, operation.ended);
      assert.ok(Array.isArray(end.error) && end.error.length > 0, JSON.stringify(end));
      assert.deepEqual(operation.values, []);
      assert.deepEqual(await results(on, '{ hello }'), [{ data: { hello: 'world' } }]);
      assert.equal(on.seen.sockets.length, 1, 'the second had another socket');
      await dispose(on);
    },
  ],
  [
    'connection_init with `deny` is closed with 4403',
    async () => {
      const on = client({ connectionParams: { authorization: 'deny' } });
      const operation = subscribe(on, '{ hello }');
      const end = await within('a close', 5_000, operation.ended);
      assert.equal(end.error?.code, 4403, JSON.stringify(end));
      assert.deepEqual(operation.values, []);
      await dispose(on);
    },
  ],
  [
    'a socket without connection_init is closed with 4408',
    async () => {
      const { seen, closed } = raw(PROTOCOL);
      assert.equal(await within('a close', 10_000, closed), 4408);
      assert.ok(seen.opened);
    },
  ],
  [
    'a socket that offers no subprotocol is closed with 4406',
    async () => {
      const { seen, closed } = raw([]);
      assert.equal(await within('a close', 5_000, closed), 4406);
      assert.ok(seen.opened);
    },
  ],
  [
    'a client of another subprotocol refuses the handshake itself',
    async () => {
      const { seen, closed } = raw('other');
      await within('a close', 5_000, closed);
      assert.equal(seen.opened, false, 'the socket opened');
      assert.equal(seen.error?.message, 'Server sent no subprotocol');
    },
  ],
]);
