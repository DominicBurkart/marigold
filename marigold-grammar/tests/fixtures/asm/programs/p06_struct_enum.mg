struct Reading {
    sensor: u32,
    value: u32
}
enum Level { Low, High }
fn to_reading(x: u32) -> Reading { Reading { sensor: x % 3, value: x * 7 } }
fn read_value(r: Reading) -> u32 { r.value }
range(0, 20).map(to_reading).map(read_value).return
