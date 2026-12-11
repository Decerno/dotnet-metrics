module S1b

let sumProd (n: int) =
    let mutable sum = 0.0 // C1'
    let mutable prod = 1.0 // C
    for i in 1 .. n do
        sum <- sum + float i (* running total *)
        prod <- prod * float i
        foo sum prod
