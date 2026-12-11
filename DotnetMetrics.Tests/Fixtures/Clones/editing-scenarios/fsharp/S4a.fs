module S4a

let sumProd (n: int) =
    let mutable prod = 1.0
    let mutable sum = 0.0 // C1
    for i in 1 .. n do
        sum <- sum + float i
        prod <- prod * float i
        foo sum prod
