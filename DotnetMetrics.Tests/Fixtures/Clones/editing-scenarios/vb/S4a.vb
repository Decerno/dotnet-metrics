Class S4a
    Sub SumProd(n As Integer)
        Dim prod As Single = 1.0F
        Dim sum As Single = 0.0F ' C1
        For i As Integer = 1 To n
            sum = sum + i
            prod = prod * i
            Foo(sum, prod)
        Next
    End Sub
End Class
