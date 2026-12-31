// api.js -- The module's methods for a page's web worker, linked with --post-js.
//
//   const miser = await createMiser({ print, printErr, hostFunctions });
//   miser.boot(bytes);                      // once: load a world
//   miser.call('my-app:answer', 'text');    // as often as wanted: a string
//   miser.hostFunctions['page.url'] = () => location.href;   // for HOST-CALL
//
// boot and call throw an Error if Lisp gives no answer. After an unhandled
// Lisp error or a call of EXIT the world goes on, and can be called again.
// If the VM itself ends, the error's property ended is true, and every later
// call throws too.

Module['hostFunctions'] ??= {};

{
  // lisp.state is new, then ready, running during a call, and ended.
  const threads = typeof PThread === 'undefined' ? null : PThread;

  const end = () => {
    lisp.state = 'ended';
    threads?.terminateAllThreads();
  };

  const enter = (expected, action) => {
    if (lisp.state !== expected) {
      throw new Error({
        new: 'no world is loaded; call boot first',
        ready: 'a world is already loaded',
        running: 'Lisp is running a call, which has to return first',
        ended: 'the Lisp program has ended',
      }[lisp.state]);
    }
    lisp.state = 'running';
    let status = 2;
    let message;
    try {
      status = action();
      message = decodeText(_miser_result(), _miser_result_bytes());
    } catch (error) { // the VM trapped, aborted, or exited
      status = 2;
      message = error === 'unwind' ? 'a thread of the VM trapped' : String(error);
    }
    if (status === 2) {
      end();
    } else {
      lisp.state = 'ready';
    }
    if (status !== 0) {
      const error = new Error(message);
      error.ended = status === 2;
      throw error;
    }
    return message;
  };

  Module['boot'] = (world) => {
    enter('new', () => {
      const path = '/world.mir';
      const name = new TextEncoder().encode(path + '\0');
      const start = _malloc(name.length);
      HEAPU8.set(name, start);
      FS.writeFile(path, world instanceof ArrayBuffer ? new Uint8Array(world) : world);
      try {
        return _miser_boot(start);
      } finally { // the VM has a copy of its own
        FS.unlink(path);
        _free(start);
      }
    });
  };

  Module['call'] = (name, argument = '') =>
    enter('ready', () => {
      const encoder = new TextEncoder();
      const nameBytes = encoder.encode(name);
      const argumentBytes = encoder.encode(argument);
      const start = _malloc(nameBytes.length + argumentBytes.length + 1);
      if (!start) {
        throw new Error('out of memory for the arguments');
      }
      HEAPU8.set(nameBytes, start);
      HEAPU8.set(argumentBytes, start + nameBytes.length);
      try {
        return _miser_call(start, nameBytes.length, start + nameBytes.length, argumentBytes.length);
      } finally {
        _free(start);
      }
    });

  if (threads) {
    // A thread can end the program, or trap, while no call runs.
    const quit = quit_;
    quit_ = (status, error) => {
      end();
      quit(status, error);
    };
    for (const worker of threads.unusedWorkers) {
      worker.onerror = (event) => {
        const message = `a thread of the VM failed: ${event.message ?? 'its script cannot be loaded'}`;
        err(`miser: ${message}`);
        end();
        readyPromiseReject(new Error(message));
      };
    }
  }
}
