// The cases of graphql-upload's own tests of `processRequest`, sent to the server by Node's
// `FormData`, `File` and `fetch`. That package publishes neither its tests nor files for them, so
// there is nothing of it to install. A case that names `departs` is answered differently here.
//
// Its cases of `maxFiles`, `maxFileSize` and `maxFieldSize`, and of an aborted request, are not
// here: the crates' own tests hold those, with exact numbers.

import assert from 'node:assert/strict';

import { runCases, serverUrl } from './cases.mjs';

const url = serverUrl();

const FILE = '{ name type text }';
const ONE = `mutation($file: Upload) { one(file: $file) ${FILE} }`;
const MANY = `mutation($files: [Upload!]!) { many(files: $files) ${FILE} }`;
const IGNORE = `mutation($a: Upload, $b: Upload) { ignore(file: $a) one(file: $b) ${FILE} }`;

const file = (content, name, type = 'text/plain') => new File([content], name, { type });
const received = (text, name, type = 'text/plain') => ({ name, type, text });
const operations = (query, variables) => JSON.stringify({ query, variables });
const oneFile = () => operations(ONE, { file: null });
const mapOfOne = JSON.stringify({ 1: ['variables.file'] });

/** A form of `parts`, each `[name, value]`, in that order. */
function form(parts) {
  const body = new FormData();
  for (const [name, value] of parts) body.append(name, value);
  return body;
}

/** Posts `body`, and answers with the status and the result. */
async function post(body, headers = {}) {
  const response = await fetch(url, {
    method: 'POST',
    headers: { 'GraphQL-Require-Preflight': '1', ...headers },
    body,
    // A client that hangs is a failure.
    signal: AbortSignal.timeout(10_000),
  });
  const text = await response.text();
  return { status: response.status, result: text ? JSON.parse(text) : undefined };
}

/** A case that is answered 200 with `data`. */
const answered = (name, parts, data) => [
  name,
  async () => {
    const { status, result } = await post(form(parts));
    assert.equal(status, 200, JSON.stringify(result));
    assert.deepEqual(result, { data });
  },
];

/** A case whose request is refused with 400 and a reason. */
const refused = (name, body, { departs, headers } = {}) => [
  departs ? `${name} [departs: ${departs}]` : name,
  async () => {
    const { status, result } = await post(body(), headers);
    assert.equal(status, 400, JSON.stringify(result));
    // A refusal of the head alone states no reason, and would not say that the form was read.
    assert.ok(result?.errors?.length > 0, `no reason: ${JSON.stringify(result)}`);
  },
];

/** A form whose `map` places files, one for each of its keys, at paths that must be refused. */
const badPaths = (name, variables, map, options) =>
  refused(
    name,
    () =>
      form([
        ['operations', operations(ONE, variables)],
        ['map', JSON.stringify(map)],
        ...Object.keys(map).map((key) => [key, file('a', 'a.txt')]),
      ]),
    options,
  );

/** A request with one file, whose `operations` and `map` are these texts. */
const texts = (name, ops, map) =>
  refused(name, () =>
    form([
      ['operations', ops],
      ['map', map],
      ['1', file('a', 'a.txt')],
    ]),
  );

await runCases([
  answered(
    'no files',
    [
      ['operations', operations('{ hello }')],
      ['map', '{}'],
    ],
    { hello: 'world' },
  ),
  [
    'a file with no name',
    async () => {
      const body = form([
        ['operations', oneFile()],
        ['map', mapOfOne],
        ['1', file('a', '', 'application/octet-stream')],
      ]);
      // How a runtime spells a `File` without a name is its own, so what is sent is looked at.
      const sent = await new Request(url, { method: 'POST', body }).text();
      assert.ok(!sent.includes('filename'), 'this runtime names the file in the request');
      const { status, result } = await post(body);
      assert.equal(status, 200, JSON.stringify(result));
      assert.deepEqual(result, {
        data: { one: received('a', null, 'application/octet-stream') },
      });
    },
  ],
  ...['a.txt', '你好.txt'].map((name) =>
    answered(
      `a file named ${name}`,
      [
        ['operations', oneFile()],
        ['map', mapOfOne],
        ['1', file('a', name)],
      ],
      { one: received('a', name) },
    ),
  ),
  answered(
    'one file for two places',
    [
      ['operations', operations(MANY, { files: [null, null] })],
      ['map', JSON.stringify({ 1: ['variables.files.0', 'variables.files.1'] })],
      ['1', file('a', 'a.txt')],
    ],
    { many: [received('a', 'a.txt'), received('a', 'a.txt')] },
  ),
  answered(
    'a file that nobody reads',
    [
      ['operations', operations(IGNORE, { a: null, b: null })],
      ['map', JSON.stringify({ 1: ['variables.a'], 2: ['variables.b'] })],
      ['1', file('a', 'a.txt')],
      ['2', file('b', 'b.txt')],
    ],
    { ignore: true, one: received('b', 'b.txt') },
  ),
  answered(
    'an extra part',
    [
      ['operations', oneFile()],
      ['map', mapOfOne],
      ['1', file('a', 'a.txt')],
      ['2', file('b', 'b.txt')],
    ],
    { one: received('a', 'a.txt') },
  ),
  answered(
    'a second part of one name: the first counts',
    [
      ['operations', oneFile()],
      ['map', mapOfOne],
      ['1', file('a', 'a.txt')],
      ['1', file('b', 'b.txt')],
    ],
    { one: received('a', 'a.txt') },
  ),
  [
    'a mapped file that is not sent is an error on its field',
    async () => {
      const { status, result } = await post(
        form([
          ['operations', oneFile()],
          ['map', mapOfOne],
        ]),
      );
      assert.equal(status, 200, JSON.stringify(result));
      assert.deepEqual(result.data, { one: null }, JSON.stringify(result));
      assert.equal(result.errors?.length, 1, JSON.stringify(result));
      assert.deepEqual(result.errors[0].path, ['one']);
    },
  ],
  refused(
    'a batch of two operations',
    () =>
      form([
        [
          'operations',
          JSON.stringify([
            { query: ONE, variables: { file: null } },
            { query: ONE, variables: { file: null } },
          ]),
        ],
        ['map', JSON.stringify({ 1: ['0.variables.file'], 2: ['1.variables.file'] })],
        ['1', file('a', 'a.txt')],
        ['2', file('b', 'b.txt')],
      ]),
    { departs: 'graphql-upload reads batches' },
  ),
  badPaths(
    'one path for two files',
    { file: null },
    { 1: ['variables.file'], 2: ['variables.file'] },
    { departs: 'graphql-upload keeps the later' },
  ),
  refused('`map` before `operations`', () =>
    form([
      ['map', mapOfOne],
      ['operations', oneFile()],
      ['1', file('a', 'a.txt')],
    ]),
  ),
  refused('a file before `map`', () =>
    form([
      ['operations', oneFile()],
      ['1', file('a', 'a.txt')],
      ['map', mapOfOne],
    ]),
  ),
  refused('`map` is missing', () => form([['operations', oneFile()]])),
  refused('`operations` and `map` are missing', () => form([])),
  ...['{ x }', 'null', 'true', '""'].map((text) =>
    texts(`\`operations\` = ${text}`, text, mapOfOne),
  ),
  ...['{ x }', 'null', '[]', 'true', '""', '{"1":null}', '{"1":[null]}'].map((text) =>
    texts(`\`map\` = ${text}`, oneFile(), text),
  ),
  badPaths('a path to nothing', { file: null }, { 1: ['variables.missing'] }),
  badPaths('a path to a string', { name: 'a' }, { 1: ['variables.name'] }),
  ...['reject', 'file', 'promise.then'].map((inside) =>
    badPaths(
      `a path inside an upload: variables.file.${inside}`,
      { file: null },
      { 1: ['variables.file'], 2: [`variables.file.${inside}`] },
    ),
  ),
  badPaths(
    'a path inside an upload of the same entry',
    { file: null },
    { 1: ['variables.file', 'variables.file.reject'] },
  ),
  badPaths(
    'a path inside an upload in a list',
    { files: [null] },
    { 1: ['variables.files.0'], 2: ['variables.files.0.resolve'] },
  ),
  badPaths(
    'a path to `__proto__` of an object',
    { file: { promise: { filename: 'a.txt' } } },
    { 1: ['variables.file.__proto__'] },
  ),
  badPaths(
    'a path to `__proto__` of a list',
    { files: [] },
    { 1: ['variables.files.__proto__.0'], 2: ['variables.files.0.reject'] },
  ),
  refused('`operations` = null with a file of 131,072 octets behind it', () =>
    form([
      ['operations', 'null'],
      ['map', mapOfOne],
      ['1', file('a'.repeat(131_072), 'a.txt')],
    ]),
  ),
  ...[
    ['a form that ends in the head of a part', '--abcde\r\nContent-Disposition'],
    ['a space in front of a field name', '--abcde\r\n Content-Disposition: form-data;'],
  ].map(([name, body]) =>
    refused(name, () => body, {
      headers: { 'content-type': 'multipart/form-data; boundary=abcde' },
    }),
  ),
]);
