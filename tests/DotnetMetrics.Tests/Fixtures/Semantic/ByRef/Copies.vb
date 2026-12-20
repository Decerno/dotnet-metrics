Imports System.Threading

Public Module Copies
    Sub Bump(ByRef total As Integer)
        Interlocked.Increment((total))
    End Sub
End Module
