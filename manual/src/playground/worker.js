// Runs Andy C++ off the main thread, so a long or endless program can be
// stopped by terminating this worker without freezing the page.
import init, { run } from "./pkg/ndc_wasm.js";

const ready = init();

self.onmessage = async ({ data: code }) => {
  try {
    await ready;
  } catch (err) {
    self.postMessage({ error: `The interpreter failed to load: ${err}`, crashed: true });
    return;
  }
  const started = performance.now();
  let reply;
  try {
    const result = run(code);
    reply = { output: result.output, value: result.value, error: result.error ?? null };
  } catch (panic) {
    // A Rust panic traps the wasm instance, so this worker is done for. A
    // panic is a bug in the interpreter; its message is in the console.
    console.error(panic);
    reply = {
      output: "",
      value: "",
      error:
        "internal error: Andy C++ crashed. This is a bug in the interpreter, not in your program.\n" +
        "Please report it, with the program that caused it, at https://github.com/timfennis/andy-cpp/issues\n" +
        "The browser's console has the details.",
      crashed: true,
    };
  }
  self.postMessage({ ...reply, millis: performance.now() - started });
};
