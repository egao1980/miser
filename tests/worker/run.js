// run.js -- Tests of the VM for a web worker, under Node.js.
//
//   node tests/worker/run.js [--threads] VM.js WORLD.mir...
//
// tests/worker/save.lisp saves the worlds, whose functions these tests call.
// make test-wasm-worker runs both, and make test-wasm-worker-threads the same
// tests and more, with --threads, on the VM with threads.
'use strict';

const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');

const threads = process.argv[2] === '--threads';
const [vm, ...worlds] = process.argv.slice(threads ? 3 : 2);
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

  async 'miser.HEAPU8 is the whole memory'(world) {
    const { miser } = await load(world, {
      hostFunctions: { memory: () => String(miser.HEAPU8.length) },
    });
    const before = miser.HEAPU8.length;
    assert.ok(miser.call('worker-test:echo', 'x'.repeat(before)).length === before);
    const after = Number(miser.call('worker-test:host', 'memory'));
    assert.ok(after > before);
    assert.equal(miser.HEAPU8.length, after);
  },
};

const sleep = (milliseconds) => new Promise((resolve) => setTimeout(resolve, milliseconds));

// The limit is for a hang. On a busy machine, Lisp can need several seconds.
async function until(probe) {
  for (const start = Date.now(); Date.now() - start < 60_000;) {
    const answer = probe();
    if (answer) {
      return answer;
    }
    await sleep(25);
  }
  throw new Error('nothing happened within 60 s');
}

const withoutThreads = {
  async 'a thread cannot be made'(world) {
    const { miser } = await load(world);
    const before = miser.HEAPU8.length;
    assert.match(miser.call('worker-test:one-thread', 'x'), /A thread cannot be made/);
    assert.equal(miser.HEAPU8.length, before, 'its stacks are not made');
  },
};

const withThreads = {
  async 'threads share the heap, and wait for each other'(world) {
    const { miser } = await load(world);
    assert.equal(miser.call('worker-test:one-thread', 'text'), 'text');
    assert.equal(miser.call('worker-test:share'), '40000 40000 500 500');
    assert.equal(miser.call('worker-test:time-out'), 'timed out');
  },

  async 'the memory grows while threads allocate'(world) {
    const { miser } = await load(world);
    const before = miser.HEAPU8.length;
    assert.equal(miser.call('worker-test:hold', '24'), '0 0 0 0');
    assert.ok(miser.HEAPU8.length > before + 96 * 1048576);
    assert.equal(miser.HEAPU8.buffer.byteLength, miser.HEAPU8.length);
    const text = 'π'.repeat(700_000);
    assert.ok(miser.call('worker-test:echo', text) === text);
    // And between calls, when nothing on this thread looks at the memory.
    const { miser: other } = await load(world);
    const length = other.HEAPU8.length;
    other.call('worker-test:late-hold', '16');
    await until(() => other.HEAPU8.length > length + 64 * 1048576);
    await until(() => other.call('worker-test:late-answer') === '0 0 0 0');
  },

  async 'a call makes more threads than run at once'(world) {
    const { miser } = await load(world);
    assert.equal(miser.call('worker-test:in-turn', '100'), '100');
  },

  async 'a thread goes on between calls, and collects'(world) {
    const { miser } = await load(world);
    const beats = () => Number(miser.call('worker-test:background'));
    const long = 'x'.repeat(100_000);
    let last = beats();
    for (let i = 0; i < 5; i++) {
      await sleep(400); // without a call, whose safepoints would let it collect
      assert.ok(miser.call('worker-test:echo', long) === long);
      const next = beats();
      assert.ok(next > last + 50, `${last} to ${next}`);
      last = next;
    }
    assert.ok(Number(miser.call('worker-test:stop-background')) >= last);
  },

  async 'an unhandled error ends its thread only'(world) {
    const { miser, err } = await load(world);
    assert.equal(miser.call('worker-test:failing-thread', 'why'), ':ABORT finished');
    assert.match(err.join('\n'), /Unhandled SIMPLE-ERROR: Failed: why/);
    assert.equal(miser.call('worker-test:events'), '(:CLEANUP :INIT)');
    assert.equal(miser.call('worker-test:one-thread', 'after'), 'after');
  },

  async 'EXIT ends its thread only, and an aborting EXIT the world'(world) {
    const { miser } = await load(world);
    assert.equal(miser.call('worker-test:leaving-thread', '3'), ':ABORT');
    assert.equal(miser.call('worker-test:events'), '(:INIT)'); // no exit hook
    assert.throws(() => miser.call('worker-test:aborting-thread', 'now'), { ended: true });
    assert.throws(() => miser.call('worker-test:echo', ''), /has ended/);
    const { miser: other } = await load(world);
    assert.equal(other.call('worker-test:aborting-thread', 'later'), 'started');
    await sleep(500);
    assert.throws(() => other.call('worker-test:echo', ''), /has ended/);
  },

  async 'a host function runs where the VM was made'(world) {
    let calls = 0;
    const { miser } = await load(world, {
      hostFunctions: {
        identity: (text) => text,
        count: () => { calls++; return '1'; },
        throws: () => { throw new Error('boom'); },
        reenter: () => miser.call('worker-test:echo', 'nested'),
      },
    });
    assert.equal(miser.call('worker-test:thread-host', 'identity π\0🙂'), 'π\0🙂');
    assert.match(miser.call('worker-test:thread-host', 'throws'), /failed: Error: boom/);
    assert.match(miser.call('worker-test:thread-host', 'missing'), /no host function has this name/);
    assert.match(miser.call('worker-test:thread-host', 'reenter'), /Lisp is running a call/);
    assert.equal(miser.call('worker-test:thread-hosts'), '1000');
    assert.equal(calls, 1000);
  },

  async 'a thread calls the host between calls'(world) {
    const { miser } = await load(world, {
      hostFunctions: {
        identity: (text) => text,
        reenter: () => miser.call('worker-test:echo', 'nested'),
      },
    });
    miser.call('worker-test:late-host', 'identity late');
    assert.equal(await until(() => miser.call('worker-test:late-answer')), 'late');
    miser.call('worker-test:late-host', 'reenter');
    assert.match(await until(() => miser.call('worker-test:late-answer')), /Lisp is running a call/);
    assert.equal(miser.call('worker-test:echo', 'fine'), 'fine');
  },

  async 'a thread writes to the same output'(world) {
    const { miser, out } = await load(world);
    miser.call('worker-test:thread-say', 'from a thread');
    assert.deepEqual(out, ['from a thread']);
  },

  async 'fibers and threads together'(world) {
    const { miser } = await load(world);
    assert.equal(miser.call('worker-test:park', 'a'), 'parked a');
    assert.equal(miser.call('worker-test:park-in-thread', 'b'), 'parked');
    assert.equal(miser.call('worker-test:share'), '40000 40000 500 500');
    assert.equal(miser.call('worker-test:unpark-in-thread'), 'b resumed');
    assert.equal(miser.call('worker-test:unpark', '1'), 'done a 1');
  },

  async 'a page that is not isolated gets an error at once'() {
    // What such a page's worker has: neither the flag nor the constructor.
    const shared = globalThis.SharedArrayBuffer;
    try {
      globalThis.crossOriginIsolated = false;
      await assert.rejects(createMiser(), /Cross-Origin-Opener-Policy: same-origin/);
      delete globalThis.crossOriginIsolated;
      delete globalThis.SharedArrayBuffer;
      await assert.rejects(createMiser(), /Cross-Origin-Embedder-Policy: require-corp/);
    } finally {
      delete globalThis.crossOriginIsolated;
      globalThis.SharedArrayBuffer = shared;
    }
  },

  async 'threads whose script cannot be loaded are an error'() {
    const lines = [];
    await assert.rejects(createMiser({ mainScriptUrlOrBlob: '/no-such-script.js', printErr: (line) => lines.push(line) }),
      /a thread of the VM failed: .*no-such-script/);
    assert.match(lines[0], /^miser: a thread of the VM failed/);
  },};

Object.assign(tests, threads ? withThreads : withoutThreads);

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
