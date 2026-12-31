// run.js -- Tests of the VM for a web worker, under Node.js.
//
//   node tests/worker/run.js VM.js WORLD.mir...
//
// tests/worker/save.lisp saves the worlds, whose functions these tests call.
// make test-wasm-worker runs both.
'use strict';

const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');

const [vm, ...worlds] = process.argv.slice(2);
const createMiser = require(path.resolve(vm));

async function load(world, options = {}) {
  const out = [];
  const err = [];
  const miser = await createMiser({
    print: (line) => out.push(line), printErr: (line) => err.push(line), ...options,
  });
  if (world) {
    miser.boot(fs.readFileSync(world));
  }
  return { miser, out, err };
}

const tests = {
  async 'a call returns a string, and the heap is kept'(world) {
    const { miser } = await load(world);
    assert.equal(miser.call('worker-test:echo', 'text'), 'text');
    assert.equal(miser.call('WORKER-TEST:COUNT'), '1');
    assert.equal(miser.call('worker-test:count', ''), '2');
  },

  async 'strings cross unchanged'(world) {
    const { miser } = await load(world, { hostFunctions: { identity: (text) => text } });
    for (const text of ['', 'π 🙂 é', 'a\0b', '\uFEFFmark', 'x'.repeat(3_000_000), 'π'.repeat(700_000)]) {
      assert.ok(miser.call('worker-test:echo', text) === text);
      assert.ok(miser.call('worker-test:through-host', text) === text);
    }
  },

  async 'the init hooks run once, and the toplevel does not'(world) {
    const { miser, out } = await load(world);
    assert.equal(miser.call('worker-test:events'), '(:INIT)');
    assert.equal(miser.call('worker-test:events'), '(:INIT)');
    assert.deepEqual(out, []);
  },

  async 'output is written when the call returns'(world) {
    const { miser, out } = await load(world);
    miser.call('worker-test:say', 'one');
    assert.deepEqual(out, ['one']);
    miser.call('worker-test:say', 'two');
    assert.deepEqual(out, ['one', 'two']);
  },

  async 'an unhandled error ends the call only'(world) {
    const { miser, err } = await load(world);
    assert.throws(() => miser.call('worker-test:fail', 'why'),
                  { message: 'SIMPLE-ERROR: Failed: why', ended: false });
    assert.match(err.join('\n'), /Unhandled SIMPLE-ERROR: Failed: why/);
    // Unwound: the cleanup ran, and nothing is left of the call's bindings.
    assert.equal(miser.call('worker-test:events'), '(:CLEANUP :INIT)');
    for (let i = 0; i < 2000; i++) {
      assert.throws(() => miser.call('worker-test:fail'), { ended: false });
    }
    assert.equal(miser.call('worker-test:depth'), '0');
  },

  async 'running out of stack ends the call only'(world) {
    const { miser } = await load(world);
    assert.throws(() => miser.call('worker-test:recurse'), { ended: false });
    assert.throws(() => miser.call('worker-test:recurse'), { ended: false });
    assert.equal(miser.call('worker-test:echo', 'still here'), 'still here');
  },

  async 'EXIT ends the call, and an aborting EXIT the world'(world) {
    const { miser } = await load(world);
    assert.throws(() => miser.call('worker-test:leave', '3'),
                  { message: 'EXIT was called with code 3', ended: false });
    assert.equal(miser.call('worker-test:events'), '(:CLEANUP :INIT)'); // no exit hook
    assert.throws(() => miser.call('worker-test:abort', ''), { ended: true });
    assert.throws(() => miser.call('worker-test:echo', ''), /has ended/);
  },

  async 'what cannot be called'(world) {
    const { miser } = await load(world);
    const none = /names no function in this world/;
    for (const name of ['', ':', 'echo', 'worker-test:', 'worker-test:nothing', 'nowhere:echo',
                        'worker-test:hidden']) {
      assert.throws(() => miser.call(name, ''), none, name);
    }
    assert.equal(miser.call('worker-test::hidden', ''), 'hidden');
    assert.throws(() => miser.call('worker-test:number', ''), /returned 42, which is not a string/);
  },

  async 'Lisp calls JavaScript'(world) {
    const seen = [];
    const { miser } = await load(world, {
      hostFunctions: { upcase: (text) => { seen.push(text); return text.toUpperCase(); } },
    });
    assert.equal(miser.call('worker-test:host', 'upcase straße'), 'STRASSE');
    assert.deepEqual(seen, ['straße']);
    miser.hostFunctions['late'] = () => 'added later';
    assert.equal(miser.call('worker-test:host', 'late'), 'added later');
  },

  async 'a host function that fails signals HOST-CALL-ERROR'(world) {
    const { miser } = await load(world, {
      hostFunctions: {
        throws: () => { throw new Error('boom'); },
        number: () => 42,
        promise: async () => 'late',
        reenter: () => miser.call('worker-test:echo', 'nested'),
      },
    });
    const caught = (name) => miser.call('worker-test:host-error', name);
    assert.equal(caught('throws'), 'throws: The host function "throws" failed: Error: boom');
    assert.match(caught('number'), /it returned number, not a string/);
    assert.match(caught('promise'), /it returned object, not a string/);
    assert.match(caught('missing'), /no host function has this name/);
    assert.match(caught('toString'), /no host function has this name/);
    assert.match(caught('reenter'), /Lisp is running a call/);
    assert.equal(miser.call('worker-test:echo', 'fine'), 'fine');
  },

  async 'a fiber stays suspended between calls'(world) {
    const { miser } = await load(world);
    assert.equal(miser.call('worker-test:park', 'a'), 'parked a');
    assert.equal(miser.call('worker-test:park', 'b'), 'parked b');
    assert.equal(miser.call('worker-test:echo', 'between'), 'between');
    assert.throws(() => miser.call('worker-test:fail'), { ended: false });
    assert.equal(miser.call('worker-test:unpark', '1'), 'done b 1');
    assert.equal(miser.call('worker-test:unpark', '2'), 'done a 2');
    // An error in a fiber that an earlier call started ends the later call.
    assert.equal(miser.call('worker-test:park', 'fail'), 'parked fail');
    assert.throws(() => miser.call('worker-test:unpark', '3'),
                  { message: 'SIMPLE-ERROR: Failed: 3', ended: false });
    assert.equal(miser.call('worker-test:echo', 'after'), 'after');
    assert.equal(miser.call('worker-test:park', 'c'), 'parked c');
    assert.equal(miser.call('worker-test:unpark', '4'), 'done c 4');
  },

  async 'no other world replaces the one loaded'(world) {
    const { miser } = await load(world);
    miser.FS.writeFile('/other.mir', fs.readFileSync(world));
    assert.throws(() => miser.call('worker-test:other-world', '/other.mir'),
                  { message: /keeps the world it has|RUN-WORLD was removed/, ended: false });
    assert.equal(miser.call('worker-test:echo', 'x'), 'x');
  },

  async 'boot comes first, once'(world) {
    const { miser } = await load(null);
    assert.throws(() => miser.call('worker-test:echo', ''), /call boot first/);
    miser.boot(fs.readFileSync(world));
    assert.throws(() => miser.boot(fs.readFileSync(world)), /already loaded/);
    assert.equal(miser.call('worker-test:echo', 'x'), 'x');
    assert.deepEqual(miser.FS.readdir('/').includes('world.mir'), false);
  },

  async 'a file that is no world'() {
    const { miser, err } = await load(null);
    assert.throws(() => miser.boot(new Uint8Array(100)), { ended: true });
    assert.match(err.join('\n'), /miser: /);
  },

  async 'the memory at the start is close to the world'(world) {
    const { miser } = await load(world);
    miser.call('worker-test:echo', '');
    const mebibytes = miser.HEAPU8.length / 1048576;
    const size = fs.statSync(world).size / 1048576;
    console.log(`     ${mebibytes.toFixed(1)} MiB for a world of ${size.toFixed(1)} MiB`);
    assert.ok(mebibytes < 2 * size + 24, `${mebibytes} MiB`);
  },
};

(async () => {
  let failed = 0;
  for (const world of worlds) {
    console.log(world);
    for (const [name, test] of Object.entries(tests)) {
      try {
        await test(world);
        console.log(`ok   ${name}`);
      } catch (error) {
        failed++;
        console.log(`FAIL ${name}\n${error.stack}`);
      }
    }
  }
  console.log(`${failed} of ${worlds.length * Object.keys(tests).length} tests failed.`);
  process.exitCode = failed || !worlds.length ? 1 : 0;
})();
