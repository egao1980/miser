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
  let state = 'new'; // then ready, running during a call, and ended

  const enter = (expected, action) => {
    if (state !== expected) {
      throw new Error({
        new: 'no world is loaded; call boot first',
        ready: 'a world is already loaded',
        running: 'Lisp is running a call, which has to return first',
        ended: 'the Lisp program has ended',
      }[state]);
    }
    state = 'running';
    let status = 2;
    let message;
    try {
      status = action();
      const start = _miser_result();
      const bytes = HEAPU8.subarray(start, start + _miser_result_bytes());
      message = new TextDecoder('utf-8', { ignoreBOM: true }).decode(bytes);
    } catch (error) { // the VM trapped, aborted, or exited
      status = 2;
      message = String(error);
    }
    state = status === 2 ? 'ended' : 'ready';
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
}
