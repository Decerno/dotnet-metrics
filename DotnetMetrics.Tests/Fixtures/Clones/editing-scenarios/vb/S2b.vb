Class S2b
    Sub SumProd(n As Integer)
        Dim s As Single = 0.0F ' C1
        Dim p As Single = 1.0F
        For j As Integer = 1 To n
            s = s + j
            p = p * j
            Foo(p, s)
        Next
    End Sub
End Class
