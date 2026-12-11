module S3d

let sumProd (n: int) =
    let mutable sum = 0.0 // C1
    let mutable prod = 1.0
    for i in 1 .. n do
        sum <- sum + float i
        // line deleted
        foo sum prod
