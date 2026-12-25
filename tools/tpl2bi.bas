' tpl2bi.bas - Builds an interpreter template into msc4
'
'	fbc tpl2bi.bas
'	tpl2bi targets/gb.tpl targets/gb.bi gb
'
' Writes the lines of the template as a string array, gbTpl (), that msc4gb.bas
' includes. The .tpl is the source: run this again when it changes.

Dim As Integer fIn, fOut, i, n
Dim As String ln, nm
Dim As String l (4095)

If Command (3) = "" Then Print "usage: tpl2bi in.tpl out.bi name": End 1
nm = LCase (Command (3))

fIn = FreeFile
If Open (Command (1) For Input As #fIn) <> 0 Then Print "Can't open " & Command (1): End 1
While Not Eof (fIn)
	Line Input #fIn, ln
	If Len (ln) > 0 And Right (ln, 1) = Chr (13) Then ln = Left (ln, Len (ln) - 1)
	If n > uBound (l) Then Print "Too many lines": End 1
	l (n) = ln: n = n + 1
Wend
Close #fIn

fOut = FreeFile
' (Binary: the same file, with LF, on Windows and Linux)
Kill Command (2)
Open Command (2) For Binary As #fOut
Dim As String o
o = "' Made by tools/tpl2bi.bas from " & nm & ".tpl. Do not edit." & Chr (10)
o = o & "Const " & UCase (nm) & "_TPL_LINES = " & n & Chr (10)
o = o & "Dim Shared As String " & nm & "Tpl (" & (n - 1) & ")" & Chr (10)
For i = 0 To n - 1
	' (a quote inside a string is two)
	Dim As String q = ""
	Dim As Integer j
	For j = 1 To Len (l (i))
		q = q & Mid (l (i), j, 1)
		If Mid (l (i), j, 1) = Chr (34) Then q = q & Chr (34)
	Next j
	o = o & nm & "Tpl (" & i & ") = " & Chr (34) & q & Chr (34) & Chr (10)
Next i
Put #fOut, , o
Close #fOut
Print "Wrote " & n & " lines to " & Command (2)
