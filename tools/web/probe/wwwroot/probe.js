export function report(line) {
  console.log('PROBE ' + line);
  document.getElementById('report').textContent += line + '\n';
}

export function facts() {
  const typeOf = (name) => typeof globalThis[name];
  return [
    'userAgent=' + navigator.userAgent,
    'isSecureContext=' + globalThis.isSecureContext,
    'crossOriginIsolated=' + globalThis.crossOriginIsolated,
    'SharedArrayBuffer=' + typeOf('SharedArrayBuffer'),
    'Atomics=' + typeOf('Atomics'),
    'Atomics.waitAsync=' + (typeof Atomics === 'object' ? typeof Atomics.waitAsync : 'none'),
    'AudioContext=' + typeOf('AudioContext'),
    'webkitAudioContext=' + typeOf('webkitAudioContext'),
    'OfflineAudioContext=' + typeOf('OfflineAudioContext'),
    'AudioWorkletNode=' + typeOf('AudioWorkletNode'),
    'hardwareConcurrency=' + navigator.hardwareConcurrency,
    'location=' + location.href,
  ];
}

export function createContext(rate) {
  const Constructor = globalThis.AudioContext || globalThis.webkitAudioContext;
  return rate > 0 ? new Constructor({ sampleRate: rate }) : new Constructor();
}

export function createOffline(rate) {
  return new OfflineAudioContext(1, 128, rate);
}

export function describe(context) {
  const named = (name) => (name in context ? String(context[name]) : 'absent');
  return [
    'sampleRate=' + named('sampleRate'),
    'baseLatency=' + named('baseLatency'),
    'outputLatency=' + named('outputLatency'),
    'state=' + named('state'),
    'renderQuantumSize=' + named('renderQuantumSize'),
    'audioWorklet=' + ('audioWorklet' in context ? typeof context.audioWorklet : 'absent'),
    'setSinkId=' + ('setSinkId' in context ? typeof context.setSinkId : 'absent'),
    'sinkId=' + named('sinkId'),
    'destination.maxChannelCount=' + context.destination.maxChannelCount,
    'destination.channelCount=' + context.destination.channelCount,
  ];
}

export function state(context) {
  return context.state;
}

export function resume(context) {
  return context.resume();
}

export function close(context) {
  return context.close();
}

export function whenGesture(callback) {
  document.getElementById('gesture').addEventListener('click', () => callback(), { once: true });
  globalThis.foniaGestureReady = true;
}

let counter = 0;

export function quantumOf(context) {
  const name = 'probe' + (counter += 1);
  const source = `
    class Probe extends AudioWorkletProcessor {
      constructor(options) {
        super();
        const buffer = options.processorOptions.buffer;
        this.shared = buffer ? new Int32Array(buffer) : null;
      }
      process(inputs, outputs) {
        if (this.shared) Atomics.store(this.shared, 0, 42);
        this.port.postMessage({ frames: outputs[0][0].length, channels: outputs[0].length, time: currentTime, rate: sampleRate });
        return false;
      }
    }
    registerProcessor(NAME, Probe);`.replace('NAME', JSON.stringify(name));
  const url = URL.createObjectURL(new Blob([source], { type: 'text/javascript' }));
  const buffer = typeof SharedArrayBuffer === 'function' ? new SharedArrayBuffer(16) : null;
  const view = buffer ? new Int32Array(buffer) : null;
  return context.audioWorklet.addModule(url).then(() => new Promise((resolve) => {
    const node = new AudioWorkletNode(context, name, { numberOfInputs: 0, outputChannelCount: [2], processorOptions: { buffer } });
    node.port.onmessage = (event) => {
      node.disconnect();
      const shared = view ? 'workletWroteToSharedBuffer=' + Atomics.load(view, 0) : 'no SharedArrayBuffer';
      resolve(JSON.stringify(event.data) + ' ' + shared);
    };
    node.connect(context.destination);
  }));
}

export function expectedValue(frame) {
  return Math.fround(Math.sin(frame * 0.1) * 0.9 + frame * 1e-8);
}

function compare(rendered, frames) {
  const left = rendered.getChannelData(0);
  const right = rendered.getChannelData(1);
  const different = [0, 0];
  let largest = 0;
  for (let i = 0; i < frames; i += 1) {
    const expected = expectedValue(i);
    if (left[i] !== expected) { different[0] += 1; largest = Math.max(largest, Math.abs(left[i] - expected)); }
    if (right[i] !== -expected) { different[1] += 1; largest = Math.max(largest, Math.abs(right[i] + expected)); }
  }
  return 'frames=' + frames + ' notBitEqual(left,right)=' + different.join(',') + ' largestDifference=' + largest + ' first=' + left[1] + '/' + expectedValue(1);
}

export async function offlineCheck(rate, throughGain) {
  const frames = 4096;
  const context = new OfflineAudioContext(2, frames, rate);
  await context.audioWorklet.addModule('./counter-worklet.js');
  const node = new AudioWorkletNode(context, 'counter', { numberOfInputs: 0, outputChannelCount: [2] });
  if (throughGain) {
    const gain = context.createGain();
    gain.gain.value = 1;
    node.connect(gain);
    gain.connect(context.destination);
  } else {
    node.connect(context.destination);
  }
  const rendered = await context.startRendering();
  return 'rate=' + rate + ' gain=' + (throughGain ? 'node' : 'none') + ' ' + compare(rendered, frames);
}

export function callsOf(context) {
  const source = `
    class Calls extends AudioWorkletProcessor {
      constructor() { super(); this.seen = []; }
      process(inputs, outputs) {
        this.seen.push([currentFrame, outputs[0][0].length]);
        if (this.seen.length === 40) { this.port.postMessage(this.seen); return false; }
        return true;
      }
    }
    registerProcessor('calls', Calls);`;
  const url = URL.createObjectURL(new Blob([source], { type: 'text/javascript' }));
  return context.audioWorklet.addModule(url).then(() => new Promise((resolve) => {
    const node = new AudioWorkletNode(context, 'calls', { numberOfInputs: 0, outputChannelCount: [1] });
    node.port.onmessage = (event) => {
      node.disconnect();
      const seen = event.data;
      const steps = seen.slice(1).map((entry, i) => entry[0] - seen[i][0]);
      const lengths = Array.from(new Set(seen.map((entry) => entry[1])));
      resolve('calls=' + seen.length + ' frameStepMin=' + Math.min(...steps) + ' frameStepMax=' + Math.max(...steps) + ' lengths=' + lengths.join(','));
    };
    node.connect(context.destination);
  }));
}

let kept = null;
let shared = null;

export function takeBlock(bytes) {
  kept = bytes;
  const copy = new Float32Array(bytes.byteLength / 4);
  bytes.copyTo(new Uint8Array(copy.buffer));
  return 'byteLength=' + bytes.byteLength + ' first=' + copy[0] + ',' + copy[1] + ',' + copy[copy.length - 1] + ' arrivedAs=' + bytes.constructor.name + ' methods=' + Object.getOwnPropertyNames(Object.getPrototypeOf(bytes)).join('/') + ' isDisposed=' + bytes.isDisposed;
}

export function afterBlock() {
  return 'afterTheCall isDisposed=' + kept.isDisposed;
}

export function takeCounted(bytes) {
  return bytes.byteLength;
}

export function intoShared(bytes, offset) {
  if (shared === null) {
    shared = typeof SharedArrayBuffer === 'function' ? new Float32Array(new SharedArrayBuffer(4 * 8192)) : new Float32Array(8192);
  }
  bytes.copyTo(new Uint8Array(shared.buffer, offset * 4, bytes.byteLength));
  return (typeof SharedArrayBuffer === 'function' ? 'sharedBuffer' : 'plainBuffer') + ' copiedBytes=' + bytes.byteLength + ' at=' + offset + ' back=' + shared[offset] + ',' + shared[offset + bytes.byteLength / 4 - 1];
}
