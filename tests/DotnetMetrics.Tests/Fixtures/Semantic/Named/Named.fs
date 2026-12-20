module Named

open Helpers

type Factory() =
    member _.make(count: int) = count + 1
    member _.make(size: string) = size.Length

let factory = Factory ()

let a count = factory.make (count = count)
let b size = factory.make (size = size)
let c x = check (x = 1)
let d y = check (y = 1)
let g x = ignore(x = 1)
let h y = ignore(y = 1)
