/// FNV-1a, 64-bit: a hash stable across processes, which string hashes are not.
module DotnetMetrics.Fnv

let prime = 0x100000001b3L
let offset = 0xcbf29ce484222325L

let step (h: int64) (x: int64) = (h ^^^ x) * prime

/// h with each character of s mixed in.
let text h (s: string) =
    let mutable h = h
    for c in s do
        h <- step h (int64 c)
    h
