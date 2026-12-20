export function report(line) {
  console.log('CHECK ' + line);
  document.getElementById('report').textContent += line + '\n';
}

export function query(name) {
  return new URLSearchParams(location.search).get(name) || '';
}

export function whenGesture(callback) {
  document.getElementById('gesture').addEventListener('click', () => callback(), { once: true });
}

let planned = { rate: 48000, frames: 48000 };
let last = null;
let captured = [];
let rendered = null;

export function plan(rate, frames) {
  planned = { rate: rate, frames: frames };
}

export function createOffline() {
  last = new OfflineAudioContext(1, planned.frames, planned.rate);
  return last;
}

export function renderLast() {
  return last.startRendering().then((buffer) => { rendered = buffer.getChannelData(0); });
}

const tapSource = `
class Tap extends AudioWorkletProcessor {
  process(inputs) {
    const input = inputs[0];
    if (input.length > 0) this.port.postMessage(input[0].slice());
    return true;
  }
}
registerProcessor('tap', Tap);`;

export function createRealtime() {
  const context = new AudioContext({ sampleRate: planned.rate });
  const speaker = context.destination;
  const silencer = context.createGain();
  silencer.gain.value = 0;
  silencer.connect(speaker);
  Object.defineProperty(silencer, 'maxChannelCount', { value: speaker.maxChannelCount });
  Object.defineProperty(context, 'destination', { value: silencer });
  captured = [];
  const ready = context.audioWorklet.addModule(URL.createObjectURL(new Blob([tapSource], { type: 'text/javascript' })));
  const Original = globalThis.AudioWorkletNode;
  globalThis.AudioWorkletNode = class extends Original {
    constructor(owner, name, options) {
      super(owner, name, options);
      if (name === 'fonia-drain') {
        ready.then(() => {
          const tap = new Original(owner, 'tap', { numberOfInputs: 1, numberOfOutputs: 1, outputChannelCount: [1] });
          tap.port.onmessage = (event) => { captured.push(event.data); };
          this.connect(tap);
          const silent = owner.createGain();
          silent.gain.value = 0;
          tap.connect(silent);
          silent.connect(owner.destination);
        });
      }
    }
  };
  return context;
}

export function capturedFrames() {
  return captured.reduce((sum, chunk) => sum + chunk.length, 0);
}

export function takeCaptured() {
  const all = new Float32Array(capturedFrames());
  let at = 0;
  for (const chunk of captured) { all.set(chunk, at); at += chunk.length; }
  return new Uint8Array(all.buffer);
}

export function renderedBytes() {
  return new Uint8Array(rendered.buffer, rendered.byteOffset, rendered.byteLength);
}
