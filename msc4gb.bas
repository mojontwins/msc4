' msc4gb.bas - The Game Boy's interpreter (v=3 target=gb)
' Included by msc4.bas.
'
' targets/gb.tpl is its source: RGBDS assembly in chunks, each with a
' condition on what the scripts use (see its header). It is built into the
' program: tools/tpl2bi.bas turns it into targets/gb.bi (run it when gb.tpl
' changes). template=file reads another one instead, to try changes.

#include "targets/gb.bi"

Dim Shared As String tplLines (4095)
Dim Shared As Integer tplCount

Function tplAtom (a As String) As Integer
	Dim As Integer neg, ok, v
	Dim As String k

	a = LCase (Trim (a))
	neg = 0
	If Left (a, 1) = "!" Then neg = -1: a = Trim (Mid (a, 2))

	ok = 0
	If a = "always" Then
		ok = -1
	ElseIf a = "jumptable" Then
		ok = (jumptable <> 0)
	ElseIf a = "speccy" Then
		ok = (outT = SPECCY)
	ElseIf a = "cpc" Then
		ok = (outT = CPC)
	ElseIf a = "gb" Then
		ok = (outT = GB)
	ElseIf Len (a) > 3 And Mid (a, 3, 1) = ":" Then
		k = Left (a, 2)
		v = ValInt ("&H" & Mid (a, 4)) And 255
		If k = "cu" Then
			ok = (CU (v) <> 0)
		ElseIf k = "au" Then
			ok = (AU (v) <> 0)
		ElseIf k = "rv" Then
			ok = (RV (v) <> 0)
		ElseIf k = "lv" Then
			ok = (LV (v) <> 0)
		Else
			Print "Template: unknown atom " & a: End
		End If
	Else
		Print "Template: unknown atom " & a: End
	End If

	If neg Then ok = Not ok
	Return ok
End Function

' term := atom { "|" atom }       expr := term { "," term }
Function tplEval (expr As String) As Integer
	Dim As Integer i, result, termOk
	Dim As String m, atomS

	result = -1: termOk = 0: atomS = ""
	For i = 1 To Len (expr) + 1
		If i > Len (expr) Then m = "," Else m = Mid (expr, i, 1)
		If m = "|" Or m = "," Then
			If tplAtom (atomS) Then termOk = -1
			atomS = ""
			If m = "," Then
				If Not termOk Then result = 0
				termOk = 0
			End If
		Else
			atomS = atomS & m
		End If
	Next i

	Return result
End Function

Function tplReplace (s As String, key As String, value As String) As String
	Dim As Integer p
	Dim As String r
	r = s
	p = InStr (r, key)
	While p > 0
		r = Left (r, p - 1) & value & Mid (r, p + Len (key))
		p = InStr (p + Len (value), r, key)
	Wend
	Return r
End Function

Function tplGlobals (s As String) As String
	Dim As String r
	r = tplReplace (s, "{ENTERING_INDEX_OFFSET}", Trim (Str (ENTERING_INDEX_OFFSET)))
	r = tplReplace (r, "{ITEM_SLOT}", Trim (Str (itemSlot)))
	r = tplReplace (r, "{ITEM_EMPTY}", Trim (Str (itemEmpty)))
	Return r
End Function

' The template's lines: template='s, or the built-in one
Sub tplLoad ()
	Dim As String fn, ln
	Dim As Integer fT, i

	fn = sclpGetValue ("template")
	If fn = "" Then
		For i = 0 To GB_TPL_LINES - 1: tplLines (i) = gbTpl (i): Next i
		tplCount = GB_TPL_LINES
		Exit Sub
	End If

	fT = FreeFile
	If Open (fn For Input As #fT) <> 0 Then
		Print "Can't open template " & fn
		End 1
	End If
	tplCount = 0
	While Not Eof (fT) And tplCount <= uBound (tplLines)
		Line Input #fT, ln
		If Len (ln) > 0 And Right (ln, 1) = Chr (13) Then ln = Left (ln, Len (ln) - 1)
		tplLines (tplCount) = ln: tplCount = tplCount + 1
	Wend
	Close #fT
End Sub

' Does some chunk of the template ask for this opcode ("cu:40")?
Function tplKnows (kind As String, opcode As Integer) As Integer
	Dim As Integer i
	For i = 0 To tplCount - 1
		If Left (tplLines (i), 2) = ";@" Then
			If InStr (LCase (tplLines (i)), kind & ":" & LCase (Hex (opcode, 2))) Then Return -1
		End If
	Next i
	Return 0
End Function

' An opcode the interpreter doesn't have would be skipped as if it were
' another one: better an error
Sub tplCheckOpcodes ()
	Dim As Integer i
	For i = 0 To 255
		' (TRUE, 0xF0, has no chunk: what is not a known condition is true)
		If i <> &HF0 And CU (i) And Not tplKnows ("cu", i) Then reportError ("the Game Boy's interpreter doesn't have condition 0x" & Hex (i, 2))
		If AU (i) And Not tplKnows ("au", i) Then reportError ("the Game Boy's interpreter doesn't have command 0x" & Hex (i, 2))
	Next i
End Sub

Sub tplEmitEntries (fOut As Integer, feBody () As String, feCount As Integer)
	Dim As Integer i, k, isEnt, room
	Dim As String b

	isEnt = -1: room = 0
	For i = ENTERING_INDEX_OFFSET To ENTERING_INDEX_OFFSET + maxPants * 2 - 1
		If sectOffs (i) >= 0 Then
			For k = 0 To feCount - 1
				b = tplGlobals (feBody (k))
				If isEnt Then
					b = tplReplace (b, "{comment}", "ENTERING " & room)
				Else
					b = tplReplace (b, "{comment}", "FIRE @   " & room)
				End If
				b = tplReplace (b, "{offs4}", Hex (sectOffs (i) + ENTERING_INDEX_OFFSET * 2, 4))
				b = tplReplace (b, "{index}", Trim (Str (i)))
				writeAssemblyString fOut, b
			Next k
		End If
		isEnt = Not isEnt: If isEnt Then room = room + 1
	Next i
End Sub

Sub generateInterpreter (fOut As Integer)
	Dim As Integer t, chunkOpen, active, inFE, feActive, feCount, nLines
	Dim As String ln, dirv, body
	Dim As String feBody (31)

	chunkOpen = 0: active = 0: inFE = 0: feActive = 0: feCount = 0: body = "": nLines = 0

	For t = 0 To tplCount - 1
		ln = tplLines (t)

		If Left (ln, 2) = ";@" Then
			' Close the chunk being collected
			If chunkOpen Then
				If inFE Then
					feBody (feCount) = body: feCount = feCount + 1
				ElseIf active Then
					writeAssemblyString fOut, tplGlobals (body)
				End If
			End If
			chunkOpen = 0: body = "": nLines = 0

			dirv = Trim (Mid (ln, 3))
			If dirv = "always" Then
				chunkOpen = -1: active = -1
			ElseIf Left (dirv, 5) = "when " Then
				chunkOpen = -1: active = tplEval (Mid (dirv, 6))
			ElseIf Left (dirv, 8) = "foreach " Then
				' ";@ foreach jt when EXPR"
				inFE = -1: feCount = 0
				feActive = tplEval (Mid (dirv, InStr (dirv, " when ") + 6))
				chunkOpen = -1
			ElseIf dirv = "next" Then
				chunkOpen = -1
			ElseIf dirv = "end" Then
				If feActive Then tplEmitEntries fOut, feBody (), feCount
				inFE = 0: feActive = 0: feCount = 0
			ElseIf Left (dirv, 1) = "#" Then
				' comment
			Else
				Print "Template: unknown directive " & ln: End 1
			End If
		ElseIf chunkOpen Then
			ln = LTrim (ln, Any Chr (32) & Chr (9))
			If nLines > 0 Then body = body & "|"
			body = body & ln
			nLines = nLines + 1
		End If
	Next t

	If chunkOpen And active And Not inFE Then
		writeAssemblyString fOut, tplGlobals (body)
	End If
End Sub
