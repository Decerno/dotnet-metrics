module S3e

let sumProd (n: int) =
    let mutable sum = 0.0 // C1
    let mutable prod = 1.0
    for i in 1 .. n do
        if i % 2 = 1 then sum <- sum + float i
        prod <- prod * float i
        foo sum prod
