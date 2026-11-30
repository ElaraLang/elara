// The `starlight-codeblocks` runtime that powers the Run button on Elara code blocks.
import type { Runtime } from 'starlight-codeblocks';
import type { RunRequest, RunResponse } from './worker.ts';

let compiled: Promise<WebAssembly.Module> | undefined;

function compileElaraCompiler() {
  compiled ??= WebAssembly.compileStreaming(fetch('/live/elara.wasm')).catch((e: unknown) => {
    compiled = undefined; // retry on the next run
    throw e;
  });
  return compiled;
}

const runtime: Runtime = {
  async load() {
    await compileElaraCompiler();
  },
  async run(source, { signal }) {
    const module = await compileElaraCompiler();
    const worker = new Worker(new URL('./worker.ts', import.meta.url), { type: 'module' });

    return new Promise<RunResponse>((resolve, reject) => {
      worker.onmessage = ({ data }: MessageEvent<RunResponse>) => resolve(data);
      worker.onerror = (ev) => reject(new Error('The compiler worker failed to load: ' + ev.message));
      signal.addEventListener('abort', () => reject(signal.reason));
      worker.postMessage({ module, source } satisfies RunRequest);
    }).finally(() => worker.terminate());
  },
};

export default runtime;
