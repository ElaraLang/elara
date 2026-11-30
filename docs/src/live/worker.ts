/// <reference lib="webworker" />
// Asynchronous worker to run Elara programs on wasm off the main thread
import { ConsoleStdout, Directory, File, OpenFile, PreopenDirectory, WASI } from '@bjorn3/browser_wasi_shim';

export interface RunRequest {
  module: WebAssembly.Module;
  source: string;
}

export interface RunResponse {
  stdout: string;
  /** Empty if the program ran successfully. */
  stderr: string;
}

// Run `elara run Main.elr` on a fresh in-memory file system, with `source` as Main.elr.
function runElara({ module, source }: RunRequest): RunResponse {
  const output: RunResponse = { stdout: '', stderr: '' };
  const capture = (stream: keyof RunResponse) => {
    const decoder = new TextDecoder();
    return new ConsoleStdout((bytes) => {
      output[stream] += decoder.decode(bytes, { stream: true });
    });
  };
  const wasi = new WASI(
    ['elara', 'run', 'Main.elr'],
    // The compiler unpacks its bundled standard library into $XDG_CACHE_HOME on first use.
    ['HOME=/home', 'XDG_CACHE_HOME=/home/.cache', 'XDG_CONFIG_HOME=/home/.config'],
    [
      new OpenFile(new File([])),
      capture('stdout'),
      capture('stderr'),
      new PreopenDirectory('.', new Map([['Main.elr', new File(new TextEncoder().encode(source))]])),
      new PreopenDirectory('/home', new Map([['.cache', new Directory(new Map())]])),
      new PreopenDirectory('/tmp', new Map()),
    ],
    { debug: false },
  );
  try {
    const instance = new WebAssembly.Instance(module, { wasi_snapshot_preview1: wasi.wasiImport });
    const exitCode = wasi.start(instance as { exports: { memory: WebAssembly.Memory; _start: () => unknown } });
    // The compiler also reports warnings and timings on stderr, which would make a successful run look failed.
    return exitCode === 0 ? { ...output, stderr: '' } : output;
  } catch (e) {
    return { ...output, stderr: output.stderr + (e instanceof Error ? e.message : String(e)) };
  }
}

self.onmessage = ({ data }: MessageEvent<RunRequest>) => {
  postMessage(runElara(data));
};
