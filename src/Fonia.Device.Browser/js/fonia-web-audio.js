export const version = 1;

export function getVersion() {
  return version;
}

export const workletSource = `
const WRITE = 1;
const READ = 2;
const UNDERRUNS = 3;

class FoniaDrain extends AudioWorkletProcessor {
  constructor(options) {
    super();
    const given = options.processorOptions;
    this.frames = given.frames;
    this.channels = given.channels;
    this.header = new Int32Array(given.header);
    this.data = new Float32Array(given.data);
    this.local = given.messages;
    this.quanta = 0;
    if (this.local) {
      this.port.onmessage = (event) => {
        for (const chunk of event.data.chunks) this.data.set(chunk.samples, chunk.start);
        Atomics.store(this.header, WRITE, event.data.write);
      };
    }
  }

  process(inputs, outputs) {
    const out = outputs[0];
    const quantum = out[0].length;
    const header = this.header;
    const data = this.data;
    const frames = this.frames;
    const channels = this.channels;
    const twice = 2 * frames;
    const write = Atomics.load(header, WRITE);
    let read = header[READ];
    let there = write - read;
    if (there < 0) there += twice;
    const taken = there < quantum ? there : quantum;
    const used = out.length < channels ? out.length : channels;
    for (let frame = 0; frame < taken; frame += 1) {
      let slot = read + frame;
      if (slot >= twice) slot -= twice;
      if (slot >= frames) slot -= frames;
      for (let channel = 0; channel < used; channel += 1) out[channel][frame] = data[slot * channels + channel];
    }
    for (let channel = 0; channel < out.length; channel += 1) out[channel].fill(0, channel < used ? taken : 0);
    if (taken < quantum) Atomics.add(header, UNDERRUNS, 1);
    read += taken;
    if (read >= twice) read -= twice;
    Atomics.store(header, READ, read);
    if (this.local) {
      if ((this.quanta & 7) === 0) this.port.postMessage({ read: read, underruns: Atomics.load(header, UNDERRUNS) });
      this.quanta += 1;
    }
    return true;
  }
}

registerProcessor('fonia-drain', FoniaDrain);
`;

export function createContext() {
  const Constructor = globalThis.AudioContext || globalThis.webkitAudioContext;
  return new Constructor();
}

const gestures = ['pointerdown', 'pointerup', 'touchend', 'keydown'];

export async function attach(context, frames, channels, shared) {
  const make = (bytes) => (shared ? new SharedArrayBuffer(bytes) : new ArrayBuffer(bytes));
  const header = make(32);
  const data = make(frames * channels * 4);
  const view = new Int32Array(header);
  view[0] = 1;
  view[4] = frames;
  view[5] = channels;
  const url = URL.createObjectURL(new Blob([workletSource], { type: 'text/javascript' }));
  await context.audioWorklet.addModule(url);
  URL.revokeObjectURL(url);
  const node = new AudioWorkletNode(context, 'fonia-drain', {
    numberOfInputs: 0,
    numberOfOutputs: 1,
    outputChannelCount: [channels],
    processorOptions: { header: header, data: data, frames: frames, channels: channels, messages: !shared },
  });
  const link = { node: node, header: view, storage: data, pending: [], messages: !shared, failed: false };
  if (!shared) {
    node.port.onmessage = (event) => {
      Atomics.store(view, 2, event.data.read);
      Atomics.store(view, 3, event.data.underruns);
    };
  }
  node.onprocessorerror = () => { link.failed = true; };
  node.connect(context.destination);
  link.wake = () => {
    if (context.state !== 'running' && context.state !== 'closed') context.resume().catch(() => {});
  };
  for (const kind of gestures) globalThis.addEventListener(kind, link.wake, { capture: true, passive: true });
  return link;
}

export function copyIn(link, start, bytes) {
  if (link.messages) {
    const samples = new Float32Array(bytes.byteLength / 4);
    bytes.copyTo(new Uint8Array(samples.buffer));
    link.pending.push({ start: start, samples: samples });
  } else {
    bytes.copyTo(new Uint8Array(link.storage, start * 4, bytes.byteLength));
  }
}

export function publish(link, write) {
  if (link.messages) {
    const chunks = link.pending;
    link.pending = [];
    link.node.port.postMessage({ chunks: chunks, write: write }, chunks.map((chunk) => chunk.samples.buffer));
  } else {
    Atomics.store(link.header, 1, write);
  }
}

export function readIndex(link) {
  return Atomics.load(link.header, 2);
}

export function underruns(link) {
  return Atomics.load(link.header, 3);
}

export function failed(link) {
  return link.failed ? 1 : 0;
}

export function stateCode(context) {
  switch (context.state) {
    case 'suspended': return 0;
    case 'running': return 1;
    case 'closed': return 2;
    default: return 3;
  }
}

export function resume(context) {
  return context.resume().then(() => stateCode(context));
}

export function release(link) {
  for (const kind of gestures) globalThis.removeEventListener(kind, link.wake, { capture: true });
  link.node.disconnect();
}

export function close(context) {
  return context.state === 'closed' ? Promise.resolve() : context.close();
}
