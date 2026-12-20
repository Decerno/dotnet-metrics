Imports System.Threading

Public Module Calls
    Sub M1()
        Dim n As Integer
        If TryLoad(Read(1, Environment.ProcessorCount), n) Then Fail(n + Environment.ExitCode)
        Use(n)
    End Sub

    Sub M2()
        Dim n As Integer
        If TryLoad(Read(2, Environment.ProcessorCount), n) Then Fail(n + Environment.ExitCode)
        Use(n)
    End Sub

    Sub M3()
        Dim n As Integer
        If TryLoad(Read(3, Environment.ProcessorCount), n) Then Fail(n + Environment.ExitCode)
        Use(n)
    End Sub

    Function Parse(s As String) As Integer
        Dim n As Integer
        Integer.TryParse(s, n)
        Return n
    End Function

    Sub Count(ByRef total As Integer)
        Interlocked.Increment(total)
    End Sub
End Module
