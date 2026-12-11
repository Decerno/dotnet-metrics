Class S1b
    Sub SumProd(n As Integer)
        Dim sum As Single = 0.0F ' C1'
        Dim prod As Single = 1.0F ' C
        For i As Integer = 1 To n
            sum = sum + i ' running total
            prod = prod * i
            Foo(sum, prod)
        Next
    End Sub
End Class
