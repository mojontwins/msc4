' msc4v3100.bas - MK1 v3.100 (v=3_100 output=c)
' Included by msc4.bas.
'
' MK1 v3.100's engine has its interpreter in C (src/dev/msc.h), so msc4 writes
' no interpreter: the bytecode, msc-scripts.h (it, and the texts, as C arrays)
' and msc-config.h (which parts of the interpreter the scripts need).
'
' The language is v=3's without MK1v6's additions, plus its own sections
' (TIMER ZERO, TILE PUSHED, TILE DESTROYED: 6, 7, 9), variables, conditions
' and commands. Some have the names of MK1v6's (TIMER, WARP TO LEVEL, SET FIRE
' ZONE, FLIPFLOP) but other numbers: that is why they are all here.

' The opcodes its interpreter knows
Function v3100CheckCond (opcode As Integer) As Integer
	Select Case opcode
		Case &H01 To &H05, &H21 To &H27, &HF0: Return -1
	End Select
	reportError ("Condition not available in MK1 v3.100 @ line " & curLineNo & ": " & curLine)
	Return 0
End Function

Function v3100CheckAction (opcode As Integer) As Integer
	Select Case opcode
		Case &H00 To &H03, &H20 To &H22, &H30, &H50 To &H52, &H60 To &H65, &H6D, &H6E, &HE0 To &HE7, &HF0 To &HF5: Return -1
	End Select
	reportError ("Command not available in MK1 v3.100 @ line " & curLineNo & ": " & curLine)
	Return 0
End Function

' Its own special variables: the flag number, or -1
Function v3100Variable (nm As String) As Integer
	Select Case UCase (nm)
		Case "LEVEL": Return 229
		Case "TIMER": Return 241
		Case "MOVED_Y": Return 242
		Case "MOVED_X": Return 243
		Case "MOVED_TILE": Return 244
	End Select
	Return -1
End Function

' Its own sections: the index entry, or -1
Function v3100Section () As Integer
	If startsWith (tokens (), "timer zero") Then Return 6
	If startsWith (tokens (), "tile pushed") Then Return 7
	If startsWith (tokens (), "tile destroyed") Then Return 9
	Return -1
End Function

' MSC_FLAGS, MSC_RV_xx and MSC_LV_xx: the script uses "$n" (flag n, or special
' variable n)
Sub markFlagUse (inner As String)
	Dim As Integer n
	If Not isNumber (inner) Then Exit Sub
	n = Val (inner)
	If n > 255 Then Exit Sub
	SV (n) = -1
	If n < &HE5 And n > maxFlag Then maxFlag = n
End Sub

' Its own commands. True if cmd is one of them; its bytecode, in code
Function v3100Command (cmd As String, scmd As String, ByRef code As String) As Integer
	Select Case cmd
		Case "set"
			If scmd <> "fire" Or lCase (tokens (2)) <> "zone" Then Return 0
			If lCase (tokens (3)) = "tiles" Then
				' SET FIRE ZONE TILES X1, Y1, X2, Y2 (tiles)
				' $52 X1 Y1 X2 Y2
				code = buildAction (Chr (&H52) & pVal (tokens (4)) & pVal (tokens (5)) & pVal (tokens (6)) & pVal (tokens (7)))
			Else
				' SET FIRE ZONE X1, Y1, X2, Y2 (pixels)
				' $51 X1 Y1 X2 Y2
				code = buildAction (Chr (&H51) & pVal (tokens (3)) & pVal (tokens (4)) & pVal (tokens (5)) & pVal (tokens (6)))
			End If

		Case "warp"
			' WARP TO LEVEL L, N, X, Y [, S]: to level L (screen N, tile X, Y);
			' with S <> 0, without the level's title. The script ends.
			' (LEVEL is $229 already)
			' $6E L N X Y S
			If scmd <> "to" Or tokens (2) <> "$229" Then Return 0
			If isNumberOrVar (tokens (3)) And isNumberOrVar (tokens (4)) And isNumberOrVar (tokens (5)) And isNumberOrVar (tokens (6)) Then
				code = buildAction (Chr (&H6E) & pVal (tokens (3)) & pVal (tokens (4)) & pVal (tokens (5)) & pVal (tokens (6)) & pVal (tokens (7)))
				lastCommandWasTerminator = -1
			Else
				syntaxError
			End If

		Case "flipflop"
			' FLIPFLOP $A: $A = 1 - $A
			' $03 A
			If correctLvalue (tokens (1)) Then
				code = buildAction (Chr (&H03) & lVal (tokens (1)))
			Else
				syntaxError
			End If

		Case "reenter"
			' REENTER: enters the screen again (dead enemies stay dead). Ends
			' the clause.
			' $60
			code = buildAction (Chr (&H60))
			lastCommandWasTerminator = -1

		Case "redraw"
			' REDRAW: paints the screen again
			' $61
			code = buildAction (Chr (&H61))

		Case "repostn"
			' REPOSTN X, Y: the player to tile (X, Y), and REENTER
			' $62 X Y
			If isNumberOrVar (tokens (1)) And isNumberOrVar (tokens (2)) Then
				code = buildAction (Chr (&H62) & pVal (tokens (1)) & pVal (tokens (2)))
				lastCommandWasTerminator = -1
			Else
				syntaxError
			End If

		Case "enemy"
			' ENEMY N ON / ENEMY N OFF (N: 0, 1, 2 in the screen)
			' $63 N / $64 N
			If isNumberOrVar (tokens (1)) And lCase (tokens (2)) = "on" Then
				code = buildAction (Chr (&H63) & pVal (tokens (1)))
			ElseIf isNumberOrVar (tokens (1)) And lCase (tokens (2)) = "off" Then
				code = buildAction (Chr (&H64) & pVal (tokens (1)))
			Else
				syntaxError
			End If

		Case "safe"
			' SAFE X, Y: a safe place to come back to (DIE_AND_RESPAWN)
			' $65 X Y
			If isNumberOrVar (tokens (1)) And isNumberOrVar (tokens (2)) Then
				code = buildAction (Chr (&H65) & pVal (tokens (1)) & pVal (tokens (2)))
			Else
				syntaxError
			End If

		Case "music"
			' MUSIC N: plays song N (it becomes the level's)
			' $E7 N
			code = buildAction (Chr (&HE7) & pVal (tokens (1)))

		Case "game"
			' GAME ENDING: the game ends (the ending). The script ends.
			' $F5
			If scmd <> "ending" Then Return 0
			code = buildAction (Chr (&HF5))
			lastCommandWasTerminator = -1

		Case Else
			Return 0
	End Select
	Return -1
End Function

' ---------------------------------------------------------------------------
' C output
' ---------------------------------------------------------------------------

' "script/level1.spt" -> "LEVEL1"
Function cName (fName As String) As String
	Dim As String b, r, c
	Dim As Integer i
	b = fName
	While Instr (b, "/"): b = Mid (b, Instr (b, "/") + 1): Wend
	While Instr (b, "\"): b = Mid (b, Instr (b, "\") + 1): Wend
	If Instr (b, ".") Then b = Left (b, Instr (b, ".") - 1)
	For i = 1 To Len (b)
		c = Ucase (Mid (b, i, 1))
		If (c >= "A" And c <= "Z") Or (c >= "0" And c <= "9") Then r = r & c Else r = r & "_"
	Next i
	Return r
End Function

Sub writeCArray (fOut As Integer, arrName As String, bytes () As uByte, size As Integer)
	Dim As Integer i
	Dim As String l
	Print #fOut, "const unsigned char " & arrName & " [] = {"
	l = ""
	For i = 0 To size - 1
		l = l & Trim (Str (bytes (i)))
		If i < size - 1 Then l = l & ", "
		If (i Mod 16) = 15 Or i = size - 1 Then Print #fOut, "	" & l: l = ""
	Next i
	If size = 0 Then Print #fOut, "	0"
	Print #fOut, "};"
	Print #fOut, ""
End Sub

' Adds the script just compiled (mainBinary) to msc-scripts.h
Sub writeCScript (fOut As Integer, fName As String)
	Print #fOut, "// " & fName & " (" & mainBinIdx & " bytes)"
	Print #fOut, "#ifndef MSC_SCRIPTS_AS_RESOURCES"
	writeCArray fOut, "script_" & LCase (cName (fName)), mainBinary (), mainBinIdx
	Print #fOut, "#endif"
	Print #fOut, ""
End Sub

Sub cDefine (fOut As Integer, nombre As String, valor As String, comentario As String)
	Dim As String l
	l = "#define " & nombre
	If valor <> "" Then l = l & Space (28 - Len (l)) & valor
	If comentario <> "" Then l = l & Space (IIf (Len (l) < 36, 36 - Len (l), 1)) & "// " & comentario
	Print #fOut, l
End Sub

Function hex2 (n As Integer) As String
	Return Hex (n, 2)
End Function

Sub writeCConfig (fName As String, fileIns () As String, nScripts As Integer)
	Dim As Integer fOut, i
	Dim As String sectNames (15) = { "ENTERING_GAME", "ENTERING_ANY", "FIRE_ANY", "PLAYER_GOT_SOMETHING", _
		"PLAYER_KILLS_ENEMY", "SPECIAL_TILE", "TIMER_ZERO", "TILE_PUSHED", _
		"ENEMY_TOUCHED", "TILE_DESTROYED", "", "", "", "", "", "" }

	fOut = FreeFile
	Open fName For Output As #fOut
	Print #fOut, "// msc-config.h"
	Print #fOut, "// Generado por msc4 (v=3_100 output=c). No editar: se regenera al compilar los scripts."
	Print #fOut, "// Dice al intérprete (msc.h) qué partes necesitan los scripts del juego."
	Print #fOut, ""

	Print #fOut, "// Scripts: identificadores (índice de msc_scripts [] en msc-scripts.h)"
	For i = 0 To nScripts - 1
		cDefine fOut, "SCRIPT_" & cName (fileIns (i)), Trim (Str (i)), fileIns (i)
	Next i
	cDefine fOut, "MSC_N_SCRIPTS", Trim (Str (nScripts)), ""
	cDefine fOut, "MSC_SCRIPT_MAX_SIZE", Trim (Str (maxScriptSize)), "bytes del script más grande"
	Print #fOut, ""

	Print #fOut, "// Flags: del 0 al mayor que se usa"
	cDefine fOut, "MSC_FLAGS", Trim (Str (maxFlag + 1)), ""
	Print #fOut, ""

	Print #fOut, "// Secciones que existen en algún script"
	For i = 0 To 15
		If sectUsed (i) And sectNames (i) <> "" Then cDefine fOut, "MSC_SECT_" & sectNames (i), "", ""
	Next i
	If roomSectionsUsed Then cDefine fOut, "MSC_SECT_ROOMS", "", "ENTERING SCREEN n / PRESS FIRE AT SCREEN n"
	Print #fOut, ""

	Print #fOut, "// Condiciones (MSC_CU_xx) y acciones (MSC_AU_xx) que se usan"
	For i = 0 To 255
		If CU (i) Then cDefine fOut, "MSC_CU_" & hex2 (i), "", ""
	Next i
	For i = 0 To 255
		If AU (i) Then cDefine fOut, "MSC_AU_" & hex2 (i), "", ""
	Next i
	Print #fOut, ""

	Print #fOut, "// Variables especiales que se leen (MSC_RV_xx) o se escriben (MSC_LV_xx)"
	For i = &HE5 To &HFE
		If SV (i) Then cDefine fOut, "MSC_RV_" & hex2 (i), "", ""
	Next i
	For i = &HE5 To &HFE
		If LV (i) And SV (i) Then cDefine fOut, "MSC_LV_" & hex2 (i), "", ""
	Next i
	Print #fOut, ""

	Print #fOut, "// GET ITEM"
	cDefine fOut, "MSC_ITEM_SLOT", Trim (Str (itemSlot)), "flag con el objeto que se lleva"
	cDefine fOut, "MSC_ITEM_EMPTY", Trim (Str (itemEmpty)), "valor de ""no llevo nada"""
	Print #fOut, ""

	If textPoolIndex > 0 Then
		Print #fOut, "// Textos (TEXT BOX, DIALOG)"
		cDefine fOut, "MSC_TEXTS", "", ""
		cDefine fOut, "MSC_TEXT_MAX_LEN", Trim (Str (maxTextLen)), "caracteres del texto más largo"
		cDefine fOut, "MSC_TEXT_WIDTH", Trim (Str (textWidth)), ""
		If textRes Then
			' The texts are an (uncompressed) 128K resource: text='s binary, in
			' librarian.txt. They are copied MSC_TEXT_MAX_ENC bytes at a time.
			cDefine fOut, "MSC_TEXTS_RES", "RES_" & cName (textBinName), textBinName & " en librarian.txt"
			cDefine fOut, "MSC_TEXT_MAX_ENC", Trim (Str (maxTextEnc)), "bytes del texto codificado más largo"
		End If
	End If

	Close #fOut
	Print "Wrote " & fName
End Sub

' msc-scripts.h: its beginning, before the scripts...
Sub openCScripts ()
	fScripts = FreeFile
	Open scriptsFn For Output As #fScripts
	Print #fScripts, "// msc-scripts.h"
	Print #fScripts, "// Generado por msc4 (v=3_100 output=c). No editar."
	Print #fScripts, "// Bytecode de los scripts y textos. Con MSC_SCRIPTS_AS_RESOURCES (niveles"
	Print #fScripts, "// en 128K) los scripts van como recursos y aquí solo quedan los textos."
	Print #fScripts, ""
End Sub

' ... and its end, and msc-config.h
Sub closeCScripts (fileIns () As String, nScripts As Integer)
	Dim As Integer i, j, k

	' The scripts' index: msc_scripts [SCRIPT_X] points to X's bytecode
	Print #fScripts, "#ifndef MSC_SCRIPTS_AS_RESOURCES"
	Print #fScripts, "const unsigned char * const msc_scripts [] = {"
	For j = 0 To nScripts - 1
		Print #fScripts, "	script_" & LCase (cName (fileIns (j))) & IIf (j < nScripts - 1, ",", "")
	Next j
	Print #fScripts, "};"
	Print #fScripts, "#endif"
	Print #fScripts, ""

	' The texts (5 bits per character), used by their offset
	If textPoolIndex > 0 Then
		ReDim As uByte textBytes (lastTextOffset)
		k = 0
		For j = 0 To textPoolIndex - 1
			For i = 1 To Len (textPool (j))
				textBytes (k) = Asc (Mid (textPool (j), i, 1)): k = k + 1
			Next i
		Next j
		If Not textRes Then writeCArray fScripts, "msc_texts", textBytes (), k
	End If
	Close #fScripts
	Print "Wrote " & scriptsFn

	If allOpcodes Then
		For i = 0 To 255
			AU (i) = -1: CU (i) = -1: LV (i) = -1: RV (i) = -1: SV (i) = -1
		Next i
		For i = 0 To 15: sectUsed (i) = -1: Next i
		roomSectionsUsed = -1
	End If

	writeCConfig interpreterFn, fileIns (), nScripts
End Sub
