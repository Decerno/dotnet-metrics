module S3c

let sumProd (n: int) =
    let mutable sum = 0.0 // C1
    let mutable prod = 1.0
    for i in 1 .. n do
        sum <- sum + float i
        prod <- prod * float i
        if n % 2 = 0 then
            foo sum prod
