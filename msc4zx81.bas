' msc4zx81.bas - The ZX81's interpreter (v=3 target=zx81)
' Included by msc4.bas.
' Copyleft 2026 by The Mojon Twins

' Writes one header for MTE MK1_81 (z88dk 1.10, 16K), msc.h (or interpreter=):
' the interpreter, the bytecode and the texts. Only what the script uses gets
' code. The bytecode of each section is v3.2's, but there is no index: a table
' with the sections which are in the script, 3 bytes each.

' It has to be small, so:
' - DE is the script pointer all the time. What calls the engine saves it.
' - Commands end in ret: the address of sc_act is in the stack.
' - The last opcode of each list is not compared, as it has to be that one.
' - IX, IY, AF', I and R belong to the display of the ZX81. Never use them.
' - No quotes in the comments of the output: they go through the preprocessor.

' In the strings, | separates lines. Lines starting with . or ; are not indented.

Dim Shared As Integer z81Out

Function z81Var (n As Integer) As Integer
	Return flagRead (n) Or LV (n)
End Function

' What the ZX81 doesn't have is an error
Sub z81Check (nScripts As Integer)
	Dim As Integer i

	If nScripts > 1 Then reportError ("target=zx81 takes only one script")

	For i = 0 To 255
		If CU (i) Then
			Select Case i
				Case &H01 To &H05, &H21 To &H26, &HF0
				Case Else: reportError ("the ZX81's interpreter doesn't have condition 0x" & Hex (i, 2))
			End Select
		End If
		If AU (i) Then
			Select Case i
				Case &H00 To &H02, &H20 To &H22, &H30, &H50, &H6D, &HE1, &HE2, &HE4 To &HE6, &HF0 To &HF4
				Case &HE0: reportError ("SOUND: the ZX81 has no sound")
				Case &HE3: reportError ("TEXT: the ZX81 has only TEXT BOX")
				Case Else: reportError ("the ZX81's interpreter doesn't have command 0x" & Hex (i, 2))
			End Select
		End If
	Next i

	If flagRead (&HE6) Then reportError ("DIALOG is not available in the ZX81")
	For i = &HE2 To &HE5
		If z81Var (i) Then reportError ("the ZX81's interpreter doesn't have special variable 0x" & Hex (i, 2))
	Next i
	If z81Var (&HEF) Then reportError ("DONT_MAKE_FANTIES is not available in the ZX81")
	If z81Var (&HF0) Then reportError ("HIDE_HOTSPOTS is not available in the ZX81")
	If z81Var (&HF1) Then reportError ("TIMER is not available in the ZX81")

	For i = ENTERING_INDEX_OFFSET + maxPants * 2 To uBound (sectOffs)
		If sectOffs (i) >= 0 Then reportError ("section for screen " & ((i - ENTERING_INDEX_OFFSET) \ 2) & " but ROOMS = " & maxPants)
	Next i

	If textPoolIndex > 0 And textWidth > 28 Then reportError ("TEXT WIDTH is " & textWidth & ", 28 at most in the ZX81")
End Sub

Sub z81 (s As String)
	writeAssemblyString z81Out, s
End Sub

' Jumps to prefix_NN for each opcode used. The last one needs no comparison, but
' it has to follow: returns which one it is
Function z81Dispatch (used () As Integer, prefix As String) As Integer
	Dim As Integer i, last = -1

	For i = 0 To 254
		If used (i) Then
			If last >= 0 Then z81 "cp 0x" & Hex (last + 1, 2) & "|jp z, " & prefix & Hex (last, 2)
			last = i
		End If
	Next i

	Return last
End Function

Sub z81Special (n As Integer, comment As String, address As String)
	If z81Var (n) Then z81 "ld hl, " & address & " ; " & comment & "|cp 0x" & Hex (n, 2) & "|ret z"
End Sub

' One condition. It jumps to sc_cond if true, and to sc_skip if not
Sub z81Cond (n As Integer)
	z81 ".sc_c" & Hex (n, 2)
	Select Case n
		Case &H01: z81 "; IF A = B|call sc_rd2|cp b|jp z, sc_cond|jp sc_skip"
		Case &H02: z81 "; IF A < B|call sc_rd2|cp b|jp c, sc_cond|jp sc_skip"
		Case &H03: z81 "; IF A >= B|call sc_rd2|cp b|jp nc, sc_cond|jp sc_skip"
		Case &H04: z81 "; IF A <> B|call sc_rd2|cp b|jp nz, sc_cond|jp sc_skip"
		Case &H05: z81 "; IF NPANT = N|call sc_rdv|ld hl, _n_pant|cp (hl)|jp z, sc_cond|jp sc_skip"
		Case &H21, &H22
			z81 "; IF PLAYER IN_" & IIf (n = &H21, "X", "Y") & " A, B|call sc_rd2|ld c, a|ld a, (" & IIf (n = &H21, "_gpx", "_gpy") & ")|cp c|jp c, sc_skip|ld c, a|ld a, b|cp c|jp nc, sc_cond|jp sc_skip"
		Case &H23: z81 "; IF PLAYER TOUCHES X, Y|call sc_rd2|ld hl, sc_tx|cp (hl)|jp nz, sc_skip|inc hl|ld a, b|cp (hl)|jp z, sc_cond|jp sc_skip"
		Case &H24: z81 "; IF PLAYER FALLING|call sc_falling|jp nz, sc_cond|jp sc_skip"
		Case &H25: z81 "; IF PLAYER NOT FALLING|call sc_falling|jp z, sc_cond|jp sc_skip"
		Case &H26: z81 "; IF PLAYER STILL|ld hl, (_player + 4) ; vx|ld a, h|or l|jp nz, sc_skip|ld a, (_player + 11) ; possee|or a|jp nz, sc_cond|ld hl, (_player + 6) ; vy|ld a, h|or l|jp z, sc_cond|jp sc_skip"
		Case &HF0: z81 "; IF TRUE|jp sc_cond"
	End Select
End Sub

' One command
Sub z81Action (n As Integer)
	z81 ".sc_a" & Hex (n, 2)
	Select Case n
		Case &H00: z81 "; FLAG A = B|call sc_rd2|call sc_var|ld (hl), b|ret"
		Case &H01: z81 "; INC FLAG A, B|call sc_rd2|call sc_var|ld a, (hl)|add a, b|ld (hl), a|ret"
		Case &H02: z81 "; DEC FLAG A, B|call sc_rd2|call sc_var|ld a, (hl)|sub b|ld (hl), a|ret"
		Case &H20: z81 "; SET TILE X, Y = T|call sc_rd2|ld c, a|push bc|call sc_rdv|pop bc|jp sc_tile"
		Case &H21: z81 "; SET BEH X, Y = B|call sc_rdxy|push bc|call sc_rdv|pop bc|ld hl, _map_attr|add hl, bc|ld (hl), a|ret"
		Case &H22: z81 "; DECOS T, YX, T, YX, ..., 0xFF|ld a, (de)|inc de|cp 0xFF|ret z|ld l, a|ld a, (de)|inc de|ld c, a|rrca|rrca|rrca|rrca|and 15|ld b, a|ld a, c|and 15|ld c, a|ld a, l|call sc_tile|jr sc_a22"
		Case &H30
			z81 "; GET ITEM SET F: takes the tile where the player is|call sc_rdv|ld b, a|ld hl, _flags + " & itemSlot & "|ld a, (hl)|cp " & itemEmpty & "|ret nz ; The slot is not empty"
			z81 "ld a, (sc_tn)|ld (hl), a|ld c, b|ld b, 0|ld hl, _flags|add hl, bc|ld (hl), 1|ld bc, (sc_tx) ; C = x, B = y|xor a|jp sc_tile"
		Case &H50: z81 "; PRINT TILE X, Y = T|call sc_rd2|ld c, a|push bc|call sc_rdv|pop bc|ld (sc_ptr), de|ld h, 0|ld l, c|push hl|ld l, b|push hl|ld l, a|push hl|call _zx81_set_tile|pop hl|pop hl|pop hl|ld de, (sc_ptr)|ret"
		Case &H6D: z81 "; WARP TO N, X, Y|call sc_rdv|ld (_n_pant), a|call sc_rd2|add a, a|add a, a|ld (_gpx), a|ld a, b|add a, a|add a, a|ld (_gpy), a|ret"
		Case &HE1: z81 "; SHOW|push de|call _zx81_update|pop de|ret"
		Case &HE2: z81 "; RECHARGE|ld a, PLAYER_LIFE|ld (_player + 14), a|ret"
		Case &HE4: z81 "; EXTERN N, M|call sc_rd2|ld (sc_ptr), de|ld h, 0|ld l, a|push hl|ld l, b|push hl|call _do_extern_action|pop hl|pop hl|ld de, (sc_ptr)|ret"
		Case &HE5: z81 "; PAUSE N|call sc_rdv|push de|ld l, a|ld h, 0|call _zx81_wait|pop de|ret"
		Case &HE6: z81 "; TEXT BOX|ld a, (de)|ld l, a|inc de|ld a, (de)|ld h, a|inc de|ld bc, msc_texts|add hl, bc|push de|call _text_box|pop de|ret"
		Case &HF0: z81 "; WIN GAME|ld a, 1|ld (_script_result), a|pop hl|ret"
		Case &HF1: z81 "; GAME OVER|ld a, 2|ld (_script_result), a|pop hl|ret"
		Case &HF2: z81 "; BREAK|pop hl|ret"
		Case &HF3: z81 "; RERUN V|call sc_rdv|pop hl|jp sc_rerun"
		Case &HF4: z81 "; CALL|ld a, (de)|ld l, a|inc de|ld a, (de)|ld h, a|inc de|ld bc, msc_bytecode|add hl, bc|push de|ex de, hl|call sc_run|pop de|ret"
	End Select
End Sub

Sub z81Bytes (label As String, bytes () As uByte, size As Integer)
	Dim As Integer i
	Dim As String l

	z81 "|." & label
	For i = 0 To size - 1
		l = l & IIf (l = "", "defb ", ", ") & bytes (i)
		If (i And 15) = 15 Or i = size - 1 Then z81 l: l = ""
	Next i
End Sub

Sub writeInterpreterZX81 (fOut As Integer)
	Dim As Integer i, j, n, k, last, usesCentre
	Dim As uByte texts (16383)
	Dim As String c

	z81Out = fOut
	If AU (&H30) And itemSlot > maxFlag Then maxFlag = itemSlot

	Print #fOut, "// msc.h - the script, its texts and its interpreter, for MTE MK1_81 (ZX81)"
	Print #fOut, "// Made by msc4 (v=3 target=zx81) from the script. Do not edit, it is rewritten"
	Print #fOut, "// on every build."
	Print #fOut, ""
	Print #fOut, "#define MSC_SCRIPT"
	Print #fOut, "#define MSC_FLAGS " & (maxFlag + 1) & Chr (9) & Chr (9) & "// Flags it uses, at least"

	' So the engine leaves out what the script doesn't use
	Print #fOut, "// Sections it has"
	If sectOffs (0) >= 0 Then Print #fOut, "#define MSC_ENTERING_GAME"
	If sectOffs (3) >= 0 Then Print #fOut, "#define MSC_GOT_SOMETHING"
	If sectOffs (4) >= 0 Then Print #fOut, "#define MSC_KILLS_ENEMY"
	If sectOffs (5) >= 0 Then Print #fOut, "#define MSC_SPECIAL_TILE"
	If sectOffs (7) >= 0 Then Print #fOut, "#define MSC_TILE_PUSHED"
	If sectOffs (8) >= 0 Then Print #fOut, "#define MSC_ENEMY_TOUCHED"
	n = 0
	For i = ENTERING_INDEX_OFFSET To uBound (sectOffs)
		If sectOffs (i) >= 0 Then n = n Or IIf (i And 1, 2, 1)
	Next i
	If sectOffs (1) >= 0 Or (n And 1) Then Print #fOut, "#define MSC_ENTERING"
	If sectOffs (2) >= 0 Or (n And 2) Then Print #fOut, "#define MSC_PRESS_FIRE"

	Print #fOut, "// What it needs from the engine"
	If AU (&H6D) Or LV (&HFE) Then Print #fOut, "#define MSC_WARPS" & Chr (9) & Chr (9) & "// It may change NPANT"
	If AU (&H6D) Or LV (&HFD) Or LV (&HFC) Then Print #fOut, "#define MSC_MOVES_PLAYER" & Chr (9) & "// ... or PX and PY"
	If LV (&HFA) Or LV (&HF9) Or AU (&HE2) Then Print #fOut, "#define MSC_HUD" & Chr (9) & Chr (9) & Chr (9) & "// ... or OBJS and LIFE"
	If z81Var (&HFB) Then Print #fOut, "#define MSC_KILLED"
	If AU (&HE4) Then Print #fOut, "#define MSC_EXTERN"
	If textPoolIndex > 0 Then Print #fOut, "#define MSC_TEXT_WIDTH " & textWidth
	Print #fOut, ""

	Print #fOut, "extern unsigned char script_n;"
	Print #fOut, "extern unsigned char script_result;" & Chr (9) & "// 1 WIN GAME, 2 GAME OVER"
	Print #fOut, ""
	Print #fOut, "#asm"

	' Is the tile where the player is needed?
	usesCentre = CU (&H23) Or AU (&H30) Or flagRead (&HF8) Or flagRead (&HF7) Or flagRead (&HF6)

	n = 0
	For i = 0 To uBound (sectOffs)
		If sectOffs (i) >= 0 Then n = n + 1
	Next i

	z81 "._script_n|defb 0|._script_result|defb 0|.sc_next|defw 0 ; Next clausule"
	If flagRead (&HE9) Or LV (&HE9) Or AU (&HF3) Then z81 "._script_param|defb 0"
	If AU (&H20) Or AU (&H22) Or AU (&H30) Or AU (&H50) Or AU (&HE4) Then z81 ".sc_ptr|defw 0"
	If usesCentre Then z81 ".sc_tx|defb 0|.sc_ty|defb 0|.sc_tn|defb 0"

	' Find the section

	z81 "|; Runs section (_script_n)|._script_do"
	If flagRead (&HE9) Or LV (&HE9) Or AU (&HF3) Then z81 "ld a, 0xFF|.sc_rerun|ld (_script_param), a"
	z81 "ld a, (_script_n)|ld hl, sc_sections|ld b, " & n
	z81 ".sc_find|cp (hl)|inc hl|jr z, sc_found|inc hl|inc hl|djnz sc_find|ret|.sc_found|ld e, (hl)|inc hl|ld d, (hl)"

	If usesCentre Then
		z81 "|; TX, TY and TN: the tile in the middle of the player|ld a, (_gpy)|add a, 2|rrca|rrca|and 63|ld (sc_ty), a|add a, a|add a, a|add a, a|ld b, a"
		z81 "ld a, (_gpx)|add a, 2|rrca|rrca|and 63|ld (sc_tx), a|add a, b|ld c, a|ld b, 0|ld hl, _map_buff|add hl, bc|ld a, (hl)|ld (sc_tn), a"
	End If

	' Clausules

	z81 "|; DE = clausule: its size, conditions, 0xFF, commands, 0xFF|.sc_run|ld a, (de)|cp 0xFF|ret z|ld l, a|ld h, 0|add hl, de|ld (sc_next), hl|inc de"
	z81 ".sc_cond|ld a, (de)|inc de|inc a|jr z, sc_act"
	last = z81Dispatch (CU (), "sc_c")
	If last >= 0 Then z81Cond last

	z81 "|.sc_skip|ld de, (sc_next)|jr sc_run"

	z81 "|.sc_act|ld a, (de)|inc de|inc a|jr z, sc_run"
	z81 "ld hl, sc_act|push hl"
	last = z81Dispatch (AU (), "sc_a")
	If last >= 0 Then z81Action last

	k = last
	z81 ""
	For i = 0 To 254
		If AU (i) And i <> k Then z81Action i
	Next i

	last = -1
	For i = 0 To 254
		If CU (i) Then last = i
	Next i
	For i = 0 To 254
		If CU (i) And i <> last Then z81Cond i
	Next i

	If CU (&H24) Or CU (&H25) Then
		z81 "|; NZ if vy > 0 and it is not standing|.sc_falling|ld a, (_player + 11) ; possee|or a|jr nz, sc_not_falling|ld hl, (_player + 6) ; vy|bit 7, h|jr nz, sc_not_falling|ld a, h|or l|ret|.sc_not_falling|xor a|ret"
	End If

	' Set a tile with its own behaviour

	If AU (&H20) Or AU (&H22) Or AU (&H30) Then
		z81 "|; Tile A in C, B|.sc_tile|ld (sc_ptr), de|ld h, 0|ld l, c|push hl|ld l, b|push hl|ld l, a|push hl|ld bc, _comportamiento_tiles|add hl, bc|ld l, (hl)|ld h, 0|push hl"
		z81 "call _set_map_tile|pop hl|pop hl|pop hl|pop hl|ld de, (sc_ptr)|ret"
	End If

	' Reading

	If CU (&H01) Or CU (&H02) Or CU (&H03) Or CU (&H04) Or CU (&H21) Or CU (&H22) Or CU (&H23) Or _
		AU (&H00) Or AU (&H01) Or AU (&H02) Or AU (&H20) Or AU (&H50) Or AU (&H6D) Or AU (&HE4) Then
		z81 "|; A = first value, B = second|.sc_rd2|call sc_rdv|push af|call sc_rdv|ld b, a|pop af|ret"
	End If

	If AU (&H21) Or flagRead (&HE8) Or flagRead (&HE7) Then
		z81 "|; Reads x, y. BC = y * 8 + x|.sc_rdxy|call sc_rdv|push af|call sc_rdv|add a, a|add a, a|add a, a|ld b, a|pop af|add a, b|ld c, a|ld b, 0|ret"
	End If

	z81 "|; A = next value. 0xFF N is what flag N has, and N may be another 0xFF N|.sc_rdv|ld a, (de)|inc de|cp 0xFF|ret nz|call sc_rdv"
	If flagRead (&HE8) Then z81 "cp 0xE8 ; TILE AT|jr nz, sc_no_tile_at|call sc_rdxy|ld hl, _map_buff|add hl, bc|ld a, (hl)|ret|.sc_no_tile_at"
	If flagRead (&HE7) Then z81 "cp 0xE7 ; BEH AT|jr nz, sc_no_beh_at|call sc_rdxy|ld hl, _map_attr|add hl, bc|ld a, (hl)|ret|.sc_no_beh_at"
	z81 "call sc_var|ld a, (hl)|ret"

	z81 "|; HL = address of flag A, or of the variable. Keeps B|.sc_var"
	z81Special &HFE, "NPANT", "_n_pant"
	z81Special &HFD, "PX", "_gpx"
	z81Special &HFC, "PY", "_gpy"
	z81Special &HFB, "KILLED", "_sc_killed"
	z81Special &HFA, "OBJS", "_player + 15"
	z81Special &HF9, "LIFE", "_player + 14"
	z81Special &HF8, "TX", "sc_tx"
	z81Special &HF7, "TY", "sc_ty"
	z81Special &HF6, "TN", "sc_tn"
	z81Special &HF5, "HOTSPOT", "_hotspot_t"
	z81Special &HF4, "MOVED_TILE", "_moved_tile"
	z81Special &HF3, "MOVED_X", "_moved_x"
	z81Special &HF2, "MOVED_Y", "_moved_y"
	z81Special &HEE, "EN_T", "_en_t"
	z81Special &HED, "EN_N", "_enit"
	z81Special &HEC, "EN_X", "_en_x"
	z81Special &HEB, "EN_Y", "_en_y"
	z81Special &HEA, "OPANT", "_on_pant"
	z81Special &HE9, "PARAM", "_script_param"
	z81 "ld hl, _flags|add a, l|ld l, a|ret nc|inc h|ret"

	' The data

	z81 "|; Section, and where it is|.sc_sections"
	For i = 0 To uBound (sectOffs)
		If sectOffs (i) >= 0 Then
			Select Case i
				Case 0: c = "ENTERING GAME"
				Case 1: c = "ENTERING ANY"
				Case 2: c = "PRESS FIRE AT ANY"
				Case 3: c = "PLAYER GOT SOMETHING"
				Case 4: c = "PLAYER KILLS ENEMY"
				Case 5: c = "SPECIAL TILE TOUCHED"
				Case 7: c = "TILE PUSHED"
				Case 8: c = "ENEMY TOUCHED"
				Case Else: c = IIf (i And 1, "PRESS FIRE AT SCREEN ", "ENTERING SCREEN ") & ((i - ENTERING_INDEX_OFFSET) \ 2)
			End Select
			z81 "defb " & i & " ; " & c & "|defw msc_bytecode + " & sectOffs (i)
		End If
	Next i

	z81Bytes "msc_bytecode", mainBinary (), mainBinIdx

	If textPoolIndex > 0 Then
		n = 0
		For i = 0 To textPoolIndex - 1
			For j = 1 To Len (textPool (i))
				texts (n) = Asc (Mid (textPool (i), j, 1)): n = n + 1
			Next j
		Next i
		z81Bytes "msc_texts", texts (), n
	End If

	Print #fOut, "#endasm"
End Sub

' v=3 target=zx81 grammar=file: the language, as JSON, for editors. It has what
' v=3.1's has, and directives: what goes outside of the sections. x, y are always
' tiles, but for IN_X and IN_Y

Dim Shared As Integer z81More

Sub z81List (nm As String)
	z81More = 0
	Print #z81Out, Chr (9, 34) & nm & Chr (34) & ": ["
End Sub

Sub z81ListEnd (last As Integer = 0)
	Print #z81Out, ""
	Print #z81Out, Chr (9) & "]" & IIf (last, "", ",")
End Sub

Sub z81Item (syntax As String, help As String)
	Dim As Integer i
	Dim As String s

	For i = 1 To Len (syntax)
		s = s & IIf (Mid (syntax, i, 1) = Chr (34), "\", "") & Mid (syntax, i, 1)
	Next i
	Print #z81Out, IIf (z81More, "," & Chr (10), "") & Chr (9, 9) & "{ ""syntax"": """ & s & """, ""help"": """ & help & """ }";
	z81More = -1
End Sub

Sub z81VarItem (nm As String, n As Integer, writable As Integer, help As String)
	Print #z81Out, IIf (z81More, "," & Chr (10), "") & Chr (9, 9) & "{ ""name"": """ & nm & """, ""flag"": " & n & ", ""writable"": " & IIf (writable, "true", "false") & ", ""help"": """ & help & """ }";
	z81More = -1
End Sub

Sub writeGrammarZX81 (fName As String)
	z81Out = FreeFile
	If Open (fName For Output As #z81Out) Then Print "**ERROR** can't write " & fName: End 1

	Print #z81Out, "{"
	Print #z81Out, Chr (9) & """mode"": ""3 zx81"", ""comment"": ""#"", ""keywords"": [""IF"", ""THEN"", ""END""],"
	Print #z81Out, Chr (9) & """values"": ""a number from 0 to 254, $n (a flag), $$n (the flag whose number is in flag n), %ALIAS, a variable, or an expression"","

	z81List "directives"
	z81Item "ALIAS %NAME = n", "A name for flag n."
	z81Item "TEXT WIDTH = n", "Letters per line of the text boxes: 28 at most, and 24 if you say nothing."
	z81Item "ITEM SLOT = n", "Flag n has the item the player carries (GET ITEM)."
	z81Item "ITEM EMPTY = n", "What the item slot has when it is empty."
	z81ListEnd

	z81List "sections"
	z81Item "ENTERING GAME", "Once, when a game starts, before the first room."
	z81Item "ENTERING ANY", "Every time a room has been drawn, before ENTERING SCREEN n."
	z81Item "ENTERING SCREEN n", "Room n has been drawn. Several may share it: ENTERING SCREEN 1, 4."
	z81Item "PRESS FIRE AT ANY", "The script key (BUTTON_SCRIPT), before PRESS FIRE AT SCREEN n."
	z81Item "PRESS FIRE AT SCREEN n", "The same, in room n."
	z81Item "PLAYER GOT SOMETHING", "An object, key or refill. HOTSPOT says which."
	z81Item "PLAYER KILLS ENEMY", "Every enemy killed. EN_T is its type and EN_N its number."
	z81Item "ENEMY TOUCHED", "An enemy hits the player. Once for each collision."
	z81Item "SPECIAL TILE TOUCHED", "The middle of the player is in a tile with behaviour 128. In every step."
	z81Item "TILE PUSHED", "A box has moved (PLAYER_PUSH_BOXES). MOVED_X, MOVED_Y and MOVED_TILE say where."
	z81Item "SUB name", "Commands to run from other places, with CALL name."
	z81ListEnd

	z81List "conditions"
	z81Item "IF $f = v", "Flag f is v. Both sides can be any value."
	z81Item "IF $f <> v", "Flag f is not v."
	z81Item "IF $f < v", "Flag f is less than v."
	z81Item "IF $f > v", "Flag f is more than v."
	z81Item "IF $f <= v", "Flag f is v or less."
	z81Item "IF $f >= v", "Flag f is v or more."
	z81Item "IF NPANT = n", "The player is in room n."
	z81Item "IF PLAYER TOUCHES x, y", "The middle of the player is in tile x, y."
	z81Item "IF PLAYER IN_X x1, x2", "The player is between characters x1 and x2, both included. A tile is 4."
	z81Item "IF PLAYER IN_Y y1, y2", "The player is between characters y1 and y2, both included. A tile is 4."
	z81Item "IF PLAYER FALLING", "The player is going down."
	z81Item "IF PLAYER NOT FALLING", "The player is not going down."
	z81Item "IF PLAYER STILL", "The player is not moving."
	z81Item "IF TRUE", "Always."
	z81ListEnd

	z81List "commands"
	z81Item "$f = v", "Flag f (or a variable that can be changed) takes the value v."
	z81Item "INC $f v", "Adds v to flag f, or to a variable."
	z81Item "DEC $f v", "Takes v from flag f, or from a variable."
	z81Item "SET TILE x, y = t", "Tile t at x, y, with its behaviour, until the room is entered again."
	z81Item "SET BEH x, y = b", "Behaviour b at x, y. It looks the same."
	z81Item "PRINT TILE x, y = t", "Draws tile t at x, y. It behaves the same."
	z81Item "DECOS", "Many tiles, in less bytes: then a line x, y, t for each, and END."
	z81Item "GET ITEM SET $f", "If the item slot is empty, takes the tile where the player is and sets flag f to 1."
	z81Item "WARP TO n, x, y", "The player goes to room n, tile x, y."
	z81Item "TEXT BOX ""...""", "Shows the text until a key is pressed. A | starts a new line."
	z81Item "SHOW", "Draws the changes now."
	z81Item "PAUSE n", "Waits n pictures, 50 or 60 per second."
	z81Item "RECHARGE", "Full life."
	z81Item "EXTERN n, m", "Calls do_extern_action (n, m), in custom.h."
	z81Item "CALL name", "Runs SUB name."
	z81Item "BREAK", "Ends the section, or the SUB."
	z81Item "RERUN v", "Starts the section again, with PARAM = v."
	z81Item "WIN GAME", "The game is won."
	z81Item "GAME OVER", "The game is lost."
	z81ListEnd

	z81List "expressions"
	z81Item "TILE AT x, y", "The tile of the room at x, y."
	z81Item "BEH AT x, y", "The behaviour of the tile at x, y."
	z81Item "EMPTY", "What the item slot has when it is empty."
	z81ListEnd

	Print #z81Out, Chr (9) & """blocks"": [{ ""start"": [""DECOS"", ""DECORATIONS""], ""line"": ""x, y, t"", ""end"": [""END""], ""help"": ""Tile t at x, y."" }],"

	z81List "variables"
	z81VarItem "NPANT", &HFE, -1, "The room."
	z81VarItem "OPANT", &HEA, 0, "The room which is drawn. In ENTERING, the same as NPANT."
	z81VarItem "PX", &HFD, -1, "The player, in characters from the left. A tile is 4."
	z81VarItem "PY", &HFC, -1, "The player, in characters from the top. A tile is 4."
	z81VarItem "TX", &HF8, 0, "Tile column where the middle of the player is."
	z81VarItem "TY", &HF7, 0, "Tile row where the middle of the player is."
	z81VarItem "TN", &HF6, 0, "The tile there."
	z81VarItem "LIFE", &HF9, -1, "The life."
	z81VarItem "OBJS", &HFA, -1, "The objects."
	z81VarItem "KILLED", &HFB, -1, "The enemies killed."
	z81VarItem "HOTSPOT", &HF5, 0, "The last thing got: 1 object, 2 key, 3 refill."
	z81VarItem "EN_T", &HEE, -1, "The type of the enemy, in the sections about them."
	z81VarItem "EN_N", &HED, 0, "Its number, 0 to 2."
	z81VarItem "EN_X", &HEC, -1, "The enemy, in characters from the left."
	z81VarItem "EN_Y", &HEB, -1, "The enemy, in characters from the top."
	z81VarItem "MOVED_X", &HF3, 0, "Tile column where the box is now, in TILE PUSHED."
	z81VarItem "MOVED_Y", &HF2, 0, "Tile row where the box is now, in TILE PUSHED."
	z81VarItem "MOVED_TILE", &HF4, 0, "The tile that the box has covered."
	z81VarItem "PARAM", &HE9, -1, "The value of RERUN. 255 if the section was not run again."
	z81ListEnd -1

	Print #z81Out, "}"
	Close #z81Out
End Sub
