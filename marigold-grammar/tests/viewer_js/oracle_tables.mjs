export function byteTable(text) {
  const enc = new TextEncoder();
  const floor = new Map();
  let bytes = 0;
  let units = 0;
  for (const ch of text) {
    const n = enc.encode(ch).length;
    const w = ch.length;
    for (let k = 0; k < n; k++) { floor.set(bytes + k, { floor: units, ceil: k === 0 ? units : units + w }); }
    bytes += n;
    units += w;
  }
  floor.set(bytes, { floor: units, ceil: units });
  return { at: (b) => floor.get(b) ?? { floor: units, ceil: units }, bytes, units };
}

