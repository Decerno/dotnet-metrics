Public Module Loader
    Public Function TryLoad(key As String, limit As Integer) As Boolean
        Return key.Length < limit
    End Function

    Public Function Read(section As Integer, line As Integer) As String
        Return section.ToString() & line.ToString()
    End Function

    Public Sub Use(value As Integer)
    End Sub

    Public Sub Fail(code As Integer)
    End Sub
End Module
