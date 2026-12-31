// library.js -- What the VM imports from JavaScript, linked with --js-library.
//
// host_call (src/vm/miser.h) is the primitive HOST-CALL: it calls the function
// of Module.hostFunctions with the given name, a string in and a string out.
// Whatever goes wrong is a message for Lisp, which signals it as an error; no
// exception passes through Lisp's frames.

addToLibrary({
  host_call__deps: ['malloc'],
  host_call: (name, nameBytes, argument, argumentBytes, bytes, failed) => {
    const decode = (start, count) =>
      new TextDecoder('utf-8', { ignoreBOM: true }).decode(HEAPU8.subarray(start, start + count));
    let text;
    try {
      const key = decode(name, nameBytes);
      const functions = Module['hostFunctions'];
      if (!Object.hasOwn(functions, key)) {
        throw 'no host function has this name.';
      }
      text = functions[key](decode(argument, argumentBytes));
      if (typeof text !== 'string') {
        throw `it returned ${text === null ? 'null' : typeof text}, not a string.`;
      }
    } catch (error) {
      text = String(error);
      HEAP32[failed >> 2] = 1;
    }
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
