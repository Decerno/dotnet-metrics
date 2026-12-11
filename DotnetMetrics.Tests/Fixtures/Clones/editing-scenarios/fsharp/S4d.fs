module S4d

let sumProd (n: int) =
    let mutable sum = 0.0 // C1
    let mutable prod = 1.0
    let mutable i = 0
    while i <= n do
        sum <- sum + float i
        prod <- prod * float i
        foo sum prod
        i <- i + 1
