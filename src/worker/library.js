// library.js -- What the VM imports from JavaScript, linked with --js-library.
//
// host_call (src/vm/miser.h) is the primitive HOST-CALL: it calls the function
// of Module.hostFunctions with the given name, a string in and a string out.
// Whatever goes wrong is a message for Lisp, which signals it as an error; no
// exception passes through Lisp's frames. A call from another thread waits
// until the VM's worker runs it, where the functions and what they use live.

addToLibrary({
  // What Lisp is doing, for src/worker/api.js.
  $lisp: { state: 'new' },

  // TextDecoder does not take memory that threads share.
  $decodeText: (start, count) =>
    new TextDecoder('utf-8', { ignoreBOM: true })
      .decode(HEAPU8.{{{ SHARED_MEMORY ? 'slice' : 'subarray' }}}(start, start + count)),

  host_call__deps: ['malloc', '$lisp', '$decodeText'],
  host_call__proxy: 'sync',
  host_call: (name, nameBytes, argument, argumentBytes, bytes, failed) => {
    const state = lisp.state;
    let text;
    lisp.state = 'running'; // also if a thread calls while no call runs
    try {
      const key = decodeText(name, nameBytes);
      const functions = Module['hostFunctions'];
      if (!Object.hasOwn(functions, key)) {
        throw 'no host function has this name.';
      }
      text = functions[key](decodeText(argument, argumentBytes));
      if (typeof text !== 'string') {
        throw `it returned ${text === null ? 'null' : typeof text}, not a string.`;
      }
    } catch (error) {
      text = String(error);
      HEAP32[failed >> 2] = 1;
    }
    lisp.state = state;
    const encoded = new TextEncoder().encode(text);
    const answer = _malloc(encoded.length + 1);
    if (answer) {
      // After _malloc, which can grow the memory and so replace HEAPU8.
      HEAPU8.set(encoded, answer);
      HEAPU32[bytes >> 2] = encoded.length;
    }
    return answer;
  },
});
