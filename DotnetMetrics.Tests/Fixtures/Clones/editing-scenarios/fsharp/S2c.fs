module S2c

let sumProd (n: int) =
    let mutable sum = 0.0M // C1
    let mutable prod = 1.0M
    for i in 1 .. n do
        sum <- sum + decimal i
        prod <- prod * decimal i
        foo sum prod
