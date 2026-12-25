// A shutdown while a mutation runs. This script has a server of its own, and is given the program
// of it: closing the server's standard input is what tells it to stop.

import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';

import WebSocket from 'ws';

import { answers, freePort, runCases, sleep, until, within } from './cases.mjs';

const program = process.argv[2];
if (!program) throw new Error('run this by run.sh, which gives the program of the server');

const port = await freePort();
const url = `http://127.0.0.1:${port}/graphql`;
const server = spawn(program, [String(port)], { stdio: ['pipe', 'inherit', 'inherit'] });
// It is not left behind, however this process ends.
process.on('exit', () => server.kill('SIGKILL'));
const exited = new Promise((resolve, reject) => {
  server.on('error', reject);
  server.on('exit', (code, signal) => resolve({ code, signal }));
});
await until('the server answers', 30_000, async () => {
  if (server.exitCode !== null) throw new Error(`the server ended with ${server.exitCode}`);
  return answers(url);
});

const socket = new WebSocket(url.replace(/^http/, 'ws'), 'graphql-transport-ws');
const messages = [];
socket.on('message', (data) => messages.push(JSON.parse(data)));
socket.on('error', (error) => console.log(`the socket: ${error.message}`));
const closed = new Promise((resolve) => socket.on('close', (code) => resolve(code)));
await within(
  'open socket',
  5_000,
  new Promise((resolve) => socket.on('open', resolve)),
);
socket.send(JSON.stringify({ type: 'connection_init' }));
await until('an ack', 5_000, () => messages.some(({ type }) => type === 'connection_ack'));
const query = 'mutation { slow(ms: 500) }';
socket.send(JSON.stringify({ id: '1', type: 'subscribe', payload: { query } }));
await sleep(100);
assert.equal(messages.length, 1, 'the mutation had ended before the shutdown');
server.stdin.end();

await runCases([
  [
    'at a shutdown a begun mutation has its result',
    async () => {
      await within('a close', 10_000, closed);
      assert.deepEqual(messages.slice(1), [
        { id: '1', type: 'next', payload: { data: { slow: 'slow' } } },
        { id: '1', type: 'complete' },
      ]);
    },
  ],
  [
    'the socket is then closed with 1001',
    async () => {
      assert.equal(await within('a close', 10_000, closed), 1001);
    },
  ],
  [
    'the program then ends with 0 within 10 s',
    async () => {
      assert.deepEqual(await within('end of the program', 10_000, exited), {
        code: 0,
        signal: null,
      });
    },
  ],
]);
