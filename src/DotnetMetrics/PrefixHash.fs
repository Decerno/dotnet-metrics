/// Polynomial hashes of a sequence's prefixes modulo the prime 2^61 - 1, from
/// which the hash of any stretch takes constant time. Equal stretches, of one
/// sequence or two, hash alike; two unequal stretches of length n collide with
/// probability below n / 2^61. The hashes hold within one run only: a hash
/// stable across processes goes through Fnv.
module DotnetMetrics.PrefixHash

let private prime = (1UL <<< 61) - 1UL

let private radix = 0x9E3779B97F4A7C1UL % prime

let private times (x: uint64) (y: uint64) =
    let mutable low = 0UL
    let high = System.Math.BigMul (x, y, &low)
    // 2^64 is 8 modulo 2^61 - 1
    let r = (low &&& prime) + (low >>> 61) + (high <<< 3)
    let r = (r &&& prime) + (r >>> 61)
    if r >= prime then r - prime else r

let private minus (x: uint64) (y: uint64) = if x >= y then x - y else x + prime - y

/// The hash of values[start .. start + length - 1], by start and length.
let stretches (values: uint64 array) =
    let prefix = Array.zeroCreate (values.Length + 1)
    let power = Array.zeroCreate (values.Length + 1)
    power[0] <- 1UL
    for k in 0 .. values.Length - 1 do
        prefix[k + 1] <- (times prefix[k] radix + values[k] % prime) % prime
        power[k + 1] <- times power[k] radix
    fun start length -> minus prefix[start + length] (times prefix[start] power[length])
