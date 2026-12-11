Class S2c
    Sub SumProd(n As Integer)
        Dim sum As Integer = 0 ' C1
        Dim prod As Integer = 1
        For i As Integer = 1 To n
            sum = sum + i
            prod = prod * i
            Foo(sum, prod)
        Next
    End Sub
End Class
