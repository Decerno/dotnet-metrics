Class S3c
    Sub SumProd(n As Integer)
        Dim sum As Single = 0.0F ' C1
        Dim prod As Single = 1.0F
        For i As Integer = 1 To n
            sum = sum + i
            prod = prod * i
            If n Mod 2 = 0 Then
                Foo(sum, prod)
            End If
        Next
    End Sub
End Class
