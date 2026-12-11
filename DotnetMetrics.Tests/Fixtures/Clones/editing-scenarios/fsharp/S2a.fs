module S2a

let sumProd (n: int) =
    let mutable s = 0.0 // C1
    let mutable p = 1.0
    for j in 1 .. n do
        s <- s + float j
        p <- p * float j
        foo s p
