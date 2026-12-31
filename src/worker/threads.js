// threads.js -- What the VM with threads needs of its host, linked with --pre-js.
//
// Threads are web workers that share the VM's memory. A browser lets workers
// share memory only on a page that is cross-origin isolated. Elsewhere the
// workers would never get ready, and createMiser would wait for them for ever.

if (!ENVIRONMENT_IS_PTHREAD) {
  if (typeof SharedArrayBuffer === 'undefined' || globalThis.crossOriginIsolated === false) {
    throw new Error('Miser with threads needs a cross-origin isolated page: serve the page over ' +
      'HTTPS, or from localhost, with the headers Cross-Origin-Opener-Policy: same-origin and ' +
      'Cross-Origin-Embedder-Policy: require-corp, and its workers\' scripts with the latter. ' +
      'Without them, use the VM without threads, miser-worker.js.');
  }
  // A script that importScripts runs does not know its own address, which the
  // threads need. By default it is beside the worker's script.
  if (!ENVIRONMENT_IS_NODE && !Module['mainScriptUrlOrBlob']) {
    const directory = new URL('.', self.location.href).href;
    const script = 'miser-worker-threads.js';
    Module['mainScriptUrlOrBlob'] = Module['locateFile']?.(script, directory) ?? directory + script;
  }
  // Another thread can have grown the memory since this one last looked.
  Object.defineProperty(Module, 'HEAPU8', { get: () => HEAPU8, set: () => {}, enumerable: true });
}
