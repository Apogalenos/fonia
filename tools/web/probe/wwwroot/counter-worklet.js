class Counter extends AudioWorkletProcessor {
  process(inputs, outputs) {
    const output = outputs[0];
    const length = output[0].length;
    for (let k = 0; k < length; k += 1) {
      const value = Math.sin((currentFrame + k) * 0.1) * 0.9 + (currentFrame + k) * 1e-8;
      output[0][k] = value;
      output[1][k] = -value;
    }
    return true;
  }
}
registerProcessor('counter', Counter);
