Class S3d
    Sub SumProd(n As Integer)
        Dim sum As Single = 0.0F ' C1
        Dim prod As Single = 1.0F
        For i As Integer = 1 To n
            sum = sum + i
            ' line deleted
            Foo(sum, prod)
        Next
    End Sub
End Class
