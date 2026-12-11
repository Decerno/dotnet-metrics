module S4b

let sumProd (n: int) =
    let mutable sum = 0.0 // C1
    let mutable prod = 1.0
    for i in 1 .. n do
        prod <- prod * float i
        sum <- sum + float i
        foo sum prod
