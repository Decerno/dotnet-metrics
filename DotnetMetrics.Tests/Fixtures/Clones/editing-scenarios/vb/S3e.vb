Class S3e
    Sub SumProd(n As Integer)
        Dim sum As Single = 0.0F ' C1
        Dim prod As Single = 1.0F
        For i As Integer = 1 To n
            If i Mod 2 = 1 Then sum += i
            prod = prod * i
            Foo(sum, prod)
        Next
    End Sub
End Class
