Class S4d
    Sub SumProd(n As Integer)
        Dim sum As Single = 0.0F ' C1
        Dim prod As Single = 1.0F
        Dim i As Integer = 0
        While i <= n
            sum = sum + i
            prod = prod * i
            Foo(sum, prod)
            i += 1
        End While
    End Sub
End Class
