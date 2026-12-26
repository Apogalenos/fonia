import { dotnet } from './_framework/dotnet.js';

const tapSource = `
class Tap extends AudioWorkletProcessor {
  process(inputs) {
    let peak = 0;
    const energy = inputs[0].map((channel) => channel.reduce((sum, sample) => { peak = Math.max(peak, Math.abs(sample)); return sum + sample * sample; }, 0));
    if (peak > 0) this.port.postMessage({ peak, energy, frame: currentFrame });
    return true;
  }
}
registerProcessor('tap', Tap);`;

const seen = { contexts: [], peak: 0, blocks: 0, energy: [], heardAt: 0, pressedAt: 0, underruns: 0, header: null };
const Context = globalThis.AudioContext;
const Node = globalThis.AudioWorkletNode;

globalThis.AudioContext = class extends Context {
  constructor(options) {
    super(options);
    seen.contexts.push(this);
  }
};

globalThis.AudioWorkletNode = class extends Node {
  constructor(owner, name, options) {
    super(owner, name, options);
    seen.header = new Int32Array(options.processorOptions.header);
    this.owner = owner;
  }
  connect() {
    const owner = this.owner;
    owner.audioWorklet.addModule(URL.createObjectURL(new Blob([tapSource], { type: 'text/javascript' }))).then(() => {
      const tap = new Node(owner, 'tap', { numberOfInputs: 1, numberOfOutputs: 1 });
      tap.port.onmessage = (event) => {
        if (seen.blocks === 0) seen.heardAt = performance.now();
        seen.blocks += 1;
        seen.peak = Math.max(seen.peak, event.data.peak);
        seen.energy = event.data.energy.map((value, channel) => (seen.energy[channel] || 0) + value);
      };
      const silent = owner.createGain();
      silent.gain.value = 0;
      super.connect(tap);
      tap.connect(silent);
      silent.connect(owner.destination);
      console.log(`PAGE-READY state=${owner.state} rate=${owner.sampleRate}`);
    });
  }
};

const work = { spent: 0, calls: 0 };
const realSetTimeout = globalThis.setTimeout.bind(globalThis);
globalThis.setTimeout = (callback, delay, ...rest) => realSetTimeout((...given) => {
  const from = performance.now();
  callback(...given);
  work.spent += performance.now() - from;
  work.calls += 1;
}, delay, ...rest);

const press = () => {
  seen.blocks = 0;
  seen.pressedAt = performance.now();
};
addEventListener('pointerup', press, true);

const pause = (milliseconds) => new Promise((resolve) => realSetTimeout(resolve, milliseconds));
const click = () => {
  const at = { clientX: innerWidth / 2, clientY: innerHeight / 2, bubbles: true, cancelable: true, composed: true, pointerId: 1, pointerType: 'mouse', isPrimary: true, button: 0 };
  const target = document.elementFromPoint(at.clientX, at.clientY);
  target.dispatchEvent(new PointerEvent('pointerdown', { ...at, buttons: 1 }));
  target.dispatchEvent(new PointerEvent('pointerup', { ...at, buttons: 0 }));
};

const waited = () => (seen.blocks > 0 ? `${(seen.heardAt - seen.pressedAt).toFixed(0)}ms` : 'silent');

addEventListener('pointerup', async () => {
  await pause(1500);
  const waits = [waited()];
  for (let turn = 0; turn < 5; turn += 1) {
    click();
    await pause(700 + 13 * turn);
    waits.push(waited());
  }
  const context = seen.contexts[0];
  const underruns = Atomics.load(seen.header, 3);
  const before = { ...work };
  await pause(3000);
  console.log(`PAGE-DONE heard=${waits.every((wait) => wait !== 'silent')} state=${context && context.state} contexts=${seen.contexts.length} peak=${seen.peak.toFixed(4)} energy=${seen.energy.map((value) => value.toFixed(3))} afterClicks=${waits} underruns=${underruns} idle=${((work.spent - before.spent) / 30).toFixed(1)}% in ${work.calls - before.calls} calls isolated=${globalThis.crossOriginIsolated}`);
}, { once: true, capture: true });

const { runMain } = await dotnet.withDiagnosticTracing(false).create();
await runMain();
