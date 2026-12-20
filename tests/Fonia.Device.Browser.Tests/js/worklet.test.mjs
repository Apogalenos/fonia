import test from 'node:test';
import assert from 'node:assert/strict';
import { workletSource, version } from '../../../src/Fonia.Device.Browser/js/fonia-web-audio.js';

function load() {
  const registered = {};
  class Base {
    constructor() {
      this.port = { posted: [], postMessage(message) { this.posted.push(message); }, onmessage: null };
    }
  }
  new Function('AudioWorkletProcessor', 'registerProcessor', 'Atomics', workletSource)(
    Base,
    (name, constructor) => { registered[name] = constructor; },
    Atomics,
  );
  return registered;
}

function ringOf(frames, channels, messages) {
  const Buffer = messages ? ArrayBuffer : SharedArrayBuffer;
  const header = new Buffer(32);
  const data = new Buffer(frames * channels * 4);
  const processor = new (load()['fonia-drain'])({ processorOptions: { header, data, frames, channels, messages } });
  return { frames, channels, header: new Int32Array(header), data: new Float32Array(data), processor, written: 0 };
}

function numberOf(frame, channel) {
  return Math.fround(frame + channel / 8);
}

function write(ring, count) {
  for (let k = 0; k < count; k += 1) {
    const slot = (ring.written + k) % ring.frames;
    for (let channel = 0; channel < ring.channels; channel += 1) ring.data[slot * ring.channels + channel] = numberOf(ring.written + k, channel);
  }
  ring.written += count;
  Atomics.store(ring.header, 1, ring.written % (2 * ring.frames));
}

function outputs(channels, quantum) {
  return [Array.from({ length: channels }, () => new Float32Array(quantum).fill(7))];
}

test('the processor is registered under the name the page uses', () => {
  assert.deepEqual(Object.keys(load()), ['fonia-drain']);
});

test('the version the managed side expects is the file\'s', () => {
  assert.equal(version, 1);
});

test('every frame comes out once, in order, bit for bit, for any quantum and any ring length', () => {
  for (const frames of [1, 5, 127, 128, 129, 1000]) {
    for (const channels of [1, 2]) {
      for (const quantum of [128, 1, 127, 129, 300]) {
        const ring = ringOf(frames, channels, false);
        let heard = 0;
        for (let turn = 0; turn < 200; turn += 1) {
          const room = frames - (ring.written - heard);
          write(ring, Math.min(room, 1 + (turn % 7) * 31));
          const out = outputs(channels, quantum);
          ring.processor.process([], out);
          const taken = Math.min(ring.written - heard, quantum);
          for (let channel = 0; channel < channels; channel += 1) {
            for (let frame = 0; frame < quantum; frame += 1) {
              const expected = frame < taken ? numberOf(heard + frame, channel) : 0;
              assert.equal(Object.is(out[0][channel][frame], expected), true, `ring ${frames} quantum ${quantum} channel ${channel} frame ${frame}`);
            }
          }
          heard += taken;
        }
      }
    }
  }
});

test('a quantum the ring cannot fill is silence after what it held and is counted once', () => {
  const ring = ringOf(1000, 1, false);
  write(ring, 100);
  const out = outputs(1, 128);
  ring.processor.process([], out);
  assert.equal(out[0][0][99], numberOf(99, 0));
  assert.equal(out[0][0][100], 0);
  assert.equal(Atomics.load(ring.header, 3), 1);
  ring.processor.process([], out);
  assert.equal(Atomics.load(ring.header, 3), 2);
  assert.equal(Atomics.load(ring.header, 2), 100);
});

test('it reads the quantum from the output and never assumes 128', () => {
  const ring = ringOf(500, 2, false);
  write(ring, 500);
  const out = outputs(2, 3);
  ring.processor.process([], out);
  assert.equal(out[0][0].length, 3);
  assert.equal(Atomics.load(ring.header, 2), 3);
});

test('output channels beyond the ring\'s are silent and a narrower output is filled as far as it goes', () => {
  const wide = ringOf(100, 1, false);
  write(wide, 100);
  const out = outputs(3, 10);
  wide.processor.process([], out);
  assert.equal(out[0][0][5], numberOf(5, 0));
  assert.equal(out[0][1][5], 0);
  assert.equal(out[0][2][5], 0);
  const narrow = ringOf(100, 2, false);
  write(narrow, 100);
  const one = outputs(1, 10);
  narrow.processor.process([], one);
  assert.equal(one[0][0][5], numberOf(5, 0));
});

test('process creates no typed array and no object while it runs on the shared ring', () => {
  const ring = ringOf(1000, 2, false);
  const names = ['Float32Array', 'Int32Array', 'Uint8Array', 'Float64Array', 'Array'];
  const originals = names.map((name) => globalThis[name]);
  let created = 0;
  try {
    names.forEach((name, index) => {
      globalThis[name] = new Proxy(originals[index], { construct(target, args, newTarget) { created += 1; return Reflect.construct(target, args, newTarget); } });
    });
    const out = outputs(2, 128);
    created = 0;
    for (let turn = 0; turn < 50; turn += 1) {
      ring.processor.process([], out);
    }
  } finally {
    names.forEach((name, index) => { globalThis[name] = originals[index]; });
  }
  assert.equal(created, 0);
});

test('an error in process is not swallowed', () => {
  const ring = ringOf(10, 1, false);
  assert.throws(() => ring.processor.process([], []));
});

test('on the message route blocks arrive as messages, drain in order, and the read index and the count go back every eighth quantum', () => {
  const ring = ringOf(300, 1, true);
  const samples = new Float32Array(100).map((_, index) => numberOf(index, 0));
  ring.processor.port.onmessage({ data: { chunks: [{ start: 0, samples }], write: 100 } });
  const posted = ring.processor.port.posted;
  const out = outputs(1, 40);
  ring.processor.process([], out);
  assert.equal(out[0][0][39], numberOf(39, 0));
  assert.equal(posted.length, 1);
  assert.deepEqual(posted[0], { read: 40, underruns: 0 });
  for (let k = 0; k < 7; k += 1) ring.processor.process([], outputs(1, 40));
  assert.equal(posted.length, 1);
  ring.processor.process([], outputs(1, 40));
  assert.equal(posted.length, 2);
  assert.deepEqual(posted[1], { read: 100, underruns: 7 });
});
