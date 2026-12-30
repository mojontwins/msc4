' MSC4
' Copyleft 2025 by The Mojon Twins

#include "mtparser.bi"
#include "cmdlineparser.bi"
#include "mt5bitEsc.bi"
#include "msc4v5.bas"		' v=5.X: MTE MK1 v5 (msc3_mk1's language)

Const SPECCY = 0
Const CPC = 1
Const GB = 2
Const C64 = 3
Const ZX81 = 4

Const ENTERING_INDEX_OFFSET = 16
Const PRESS_FIRE_INDEX_OFFSET = 17

Type TypeSubroutineInfo
	subName As String 
	binAddress As Integer
End Type 

Dim Shared As Integer debug = -1
Dim Shared As Integer textDebug = 0

Dim Shared As String tokens (255)
Dim Shared As Integer curLineNo

Dim Shared As String aliases (128)
Dim Shared As Integer curAliasIndex = 0

Dim Shared As Integer AU (255), CU (255), LV (255), RV (255)
Dim Shared As Integer flagRead (255)	' Flags read ($n) and expressions: RV without the plain numbers
Dim Shared As Integer nestedAt			' TILE AT / BEH AT inside something which has its own (x, y)

Dim Shared As Integer sectOffs (255)
Dim Shared As UByte sectBinary (16383)
Dim Shared As UByte mainBinary (32767)
Dim Shared As Integer sectBinIdx, mainBinIdx
' MK2 v1: END_OF_LEVEL ends a level's scripts (each its index and sections,
' one after the other in mainBinary): where each starts
Dim Shared As Integer mk2Levels = 0
Dim Shared As Integer mk2LevelOffs (255)

Dim Shared As Integer outV = 3
Dim Shared AS Integer outT = SPECCY

' MK1 v3.1 (v=3.1 or v=3_1): the first MSC's engine. A subset of the
' language (see v31CheckCond, v31CheckAction, v31Variable), its own items
' (opcodes $48, $49, $68-$6A: nothing to do with v3.2's ITEM SLOT or v6's
' itemset) and a shorter index: 0 ENTERING ANY, 1 PRESS FIRE AT ANY, then
' 2 + 2n ENTERING SCREEN n and 3 + 2n PRESS FIRE AT SCREEN n.
Dim Shared As Integer v31 = 0
Dim Shared As Integer v4x = 0			' MK1 v4.x: v3.1's language without its items, plus SWAP, RECHARGE
Dim Shared As Integer v45 = 0			' MK1 v4.5: v4.x's, plus its sections (coins, kills), variables
Dim Shared As Integer v46 = 0			' MK1 v4.6: v4.5's, plus TEXT BOX and DEFINE TEXT
Dim Shared As Integer vmk2 = 0			' MK2 v1: v4.6's, plus items, containers, floating objects, timer
Dim Shared As Integer mk2Rampage = 0	' MK2 v1, rampage: the bytecode in RAM page SCRIPT_PAGE (the 128K), at 0xC000
Dim Shared As String namedTexts		' DEFINE TEXT: "#define TEXT_NAME offset" lines
Dim Shared As String textBinName		' text=: where the texts are (msc.h includes it)
Dim Shared As Integer curSection = -1	' The section being read (its index)
Dim Shared As Integer hasEnemyHit = 0	' MK1 v4.5: there is an ON ENEMY HIT section (5)
										' (P_INI_X/Y, SHOW_COINS...), writable TX/TY and its commands
Dim Shared As String vName
vName = "MK1 v3.1"
' Index layout: fixed sections first, then two entries per room
Dim Shared As Integer entOff = ENTERING_INDEX_OFFSET, fireOff = PRESS_FIRE_INDEX_OFFSET, hdrSize = ENTERING_INDEX_OFFSET
Dim Shared As String curLine
Declare Function v31Variable (nm As String) As Integer
Declare Function v31ReadOnly (n As Integer) As Integer

Dim Shared As String interpreterFn
Dim Shared As Integer maxPants
Dim Shared As Integer noIndexed
Dim Shared As Integer fastNPant
Dim Shared As Integer jumptable
Dim Shared As Integer banked
Dim Shared As Integer maxFlags = 0

' MK1 v3.100 (v=3_100 output=c): msc4v3100.bas
Const IDX_ROOMS = 15					' A free entry of the index: the number of screens
Dim Shared As Integer v3100 = 0
Dim Shared As Integer SV (255)			' Special variables used ($n): MSC_RV_xx, MSC_LV_xx
Dim Shared As Integer maxFlag = -1		' The highest flag used
Dim Shared As Integer sectUsed (15)
Dim Shared As Integer roomSectionsUsed
Dim Shared As Integer maxScriptSize
Dim Shared As Integer maxTextLen		' The longest text: decoded...
Dim Shared As Integer maxTextEnc		' ... and encoded
Dim Shared As Integer textRes			' textres: the texts are a resource
Dim Shared As Integer forcedTextWidth	' textwidth=N: instead of what TEXT WIDTH says
Dim Shared As String scriptsFn			' scripts=: msc-scripts.h
Dim Shared As Integer fScripts
Dim Shared As Integer allOpcodes		' allopcodes: a full interpreter (debug)
Declare Function v3100CheckCond (opcode As Integer) As Integer
Declare Function v3100CheckAction (opcode As Integer) As Integer
Declare Function v3100Variable (nm As String) As Integer
Declare Function v3100Section () As Integer
Declare Sub markFlagUse (inner As String)
Declare Function readOnlyFlag (n As Integer) As Integer
Declare Function v3100Command (cmd As String, scmd As String, ByRef code As String) As Integer

Dim Shared As Integer itemSlot
Dim Shared As Integer itemEmpty = 0

Dim Shared As Integer textWidth
Dim Shared As Integer textPoolIndex
Dim Shared As Integer lastTextOffset 
Dim Shared As String textPool (16384)
Dim Shared As Integer textOffsets (16384)
Dim Shared As Integer lastCommandWasTerminator
Dim Shared As Integer errorCount = 0

Dim Shared As TypeSubroutineInfo subInfo (128)
Dim Shared As Integer subInfoIdx = 0

'' CALL: the SUB's address is filled in when the index is written, so a SUB
'' can be called before it is defined. Where each CALL's address goes: in
'' the section being parsed (secFix*: offset in sectionCode) and, once the
'' section is in sectBinary, there (fix*: offset in sectBinary).
Dim Shared As String pendingCallName
Dim Shared As String secFixName (255), fixName (1023)
Dim Shared As Integer secFixOff (255), fixPos (1023)
Dim Shared As Integer secFixCount, fixCount

Sub reportError (msg As String)
	errorCount = errorCount + 1
	Print "*** ERROR: " & msg
End Sub

Sub addSubInfo (subName As String, binAddress As Integer)
	subInfo (subInfoIdx).subName = subName
	subInfo (subInfoIdx).binAddress = binAddress
	subInfoIdx = subInfoIdx + 1
	If subInfoIdx > 128 Then 
		Print "Warning! Too manu Subroutines!"
		subInfoIdx = 128
	End If
End Sub

Function getSubAddressByName (subName As String) As Integer
	Dim As Integer i
	subName = Lcase (subName)
	For i = 0 To subInfoIdx - 1
		If Lcase (subInfo (i).subName) = subName Then Return subInfo (i).binAddress
	Next i 
	Return -1
End Function

Sub shiftTokens (from As Integer)
	' Moves all tokens from `from` to last one step forward
	' Overwriting what's in `from`.
	Dim As Integer i
	For i = from To uBound (tokens) - 1
		tokens (i) = tokens (i + 1)
	Next i
End Sub

Sub debugPrintTokens
	Dim index As Integer = 0
	While index < 64 And tokens(index) <> ""
		Print "T" & index & "=[" & tokens(index) & "]"
		index = index + 1
	Wend
End Sub

Sub printBinStr (s As String)
	Dim As Integer i
	For i = 1 To Len (s) 
		Print Hex (Asc (Mid (s, i, 1)), 2) & " ";
	Next i
	Print
End Sub

Sub resetAliases () 
	Dim i As Integer

	For i = 0 To uBound (aliases)
		aliases (i) = ""
	Next i 
End Sub

Function encodeSpaces (b as String) As String
	Return replace (b, " ", "_")
End Function

Function decodeSpaces (b as String) As String
	Return replace (b, "_", " ")
End Function

Function addOrResolveAlias (salias As String) As Integer
	Dim i As Integer

	salias = lCase (salias)

	' Find
	For i = 0 To uBound (aliases)
		If aliases (i) = salias Then 
			'Print salias & " resolved to " & i
			Return i 
		End If 
	Next 

	' Not found, add to 1st unused slot
	For i = 0 To uBound (aliases)
		If aliases (i) = "" Then
			aliases (i) = salias 
			'Print salias & " resolved to " & i
			Return i 
		End If 
	Next 

	Print "Warning! Too many aliases, resolving to 0"
	
End Function

Sub debugPrintAliases ()
	Dim i As Integer
	For i = 0 To uBound(aliases)
		If aliases(i) <> "" Then Print "%" & aliases(i) & " -> $" & i
	Next i
End Sub 

Sub parseScriptLine (linea As String)
	Dim As Integer i
	Dim As Integer index
	Dim As Integer quotes
	Dim As String curToken, prefix, sufix
	Dim As String indirec
	Dim As String m
	Dim As String tokenAlias
	Dim As Integer aliasPos

	If debug Then Print "Parsing: " & linea
	curLine = linea

	' Preprocess so = <= >= < > != <> don't need whitespace.
	quotes = 0
	curToken = ""
	i = 1: While i <= Len (linea) 
		m = Mid (linea, i, 1)
		If quotes Then 
			' Ignore... (\" is a quote inside the string)
			If m = "\" Then
				i = i + 1
			ElseIf m = Chr(34) Then
				quotes = 0
			End If
		Else
			If m = Chr(34) Then 
				quotes = -1
			ElseIf Instr ("<>=!", m) Then
				If curToken = "" Then index = i
				curToken = curToken & m
			Else 
				If curToken <> "" Then
					'  12345679
					'     /---- i
					'  A!=B
					'   \------ index'
					prefix = "": If index >1 Then prefix = left (linea, index - 1)
					sufix = Right (linea, Len (linea) - i + 1)
					linea = prefix & " " & curToken & " " & sufix 
					i = i + 2

					curToken = ""
				End If
			End If
		End If
		i = i + 1
	Wend

	' Trim prepended ON

	If Len(linea) > 3 And Left (Ucase (linea), 3) = "ON " Then
		linea = Right (linea, Len (linea) - 3)
	End If

	' Tokenize

	parseTokenizeString linea, tokens (), ",()[]", "#"

	' Process to solve %ALIAS -> $n, even if it is prepended by an arbitrary amount of "$"
	' Also to solve &%ALIAS -> n
	' Also do special vars here
	i = 0: While i < uBound (tokens) And tokens (i) <> ""
		aliasPos = Instr(tokens(i), "%")

		If Len(tokens(i)) > 2 And Left (tokens(i), 2) = "&%" Then
			tokens(i) = Str (addOrResolveAlias (Right (tokens (i), Len (tokens (i)) - 2)))
		ElseIf aliasPos > 0 Then
			' Alias preprocessing
			tokenAlias = Right (tokens (i), Len (tokens(i)) - aliasPos)
			prefix = "": If aliasPos > 1 Then prefix = Left(tokens (i), aliasPos - 1)
			tokens (i) = prefix & "$" & addOrResolveAlias (tokenAlias)
		ElseIf v31 AndAlso Not (Ucase (tokens (i)) = "TIMER" AndAlso Not (tokens (i + 1) = "=" Or (i > 0 AndAlso LCase (tokens (i - 1)) <> "set" AndAlso LCase (tokens (i - 1)) <> "on"))) AndAlso (Instr (",NPANT,N_PANT,PX,PY,KILLED,OBJS,LIFE,TX,TY,TN,HOTSPOT,HIDE_HOTSPOTS,DONT_MAKE_FANTIES,EN_T,EN_N,EN_X,EN_Y,OPANT,O_PANT,PARAM,LEVEL,TIMER,SLOT_SELECTED,ITEM_SELECTED,", "," & Ucase (tokens (i)) & ",") Or (v45 AndAlso Instr (",P_INI_X,P_INI_Y,SHOW_COINS,KILL_SLOWLY,FANTIES_MOVE,MAKE_FANTIES,", "," & Ucase (tokens (i)) & ","))) Then
			' MK1 v3.1: its own set of special variables (the others are errors).
			' (TIMER is a keyword in SET TIMER v, l, TIMER START / STOP and the
			' ON TIMER OFF header, and a variable anywhere else)
			Dim As Integer sv = v31Variable (tokens (i))
			If sv >= 0 Then tokens (i) = "$" & sv
		ElseIf outT = ZX81 AndAlso Left (Ucase (tokens (i)), 6) = "MOVED_" AndAlso v3100Variable (tokens (i)) >= 0 Then
			' MK1_81: MOVED_TILE, MOVED_X and MOVED_Y, as MK1 v3.100's
			tokens (i) = "$" & v3100Variable (tokens (i))
		ElseIf v3100 AndAlso v3100Variable (tokens (i)) >= 0 Then
			tokens (i) = "$" & v3100Variable (tokens (i))
		ElseIf Ucase(tokens(i)) = "NPANT" Or Ucase(tokens (i)) = "N_PANT" Then
			tokens (i) = "$254"
		ElseIf Ucase(tokens (i)) = "PX" Then 
			tokens (i) = "$253"
		ElseIf Ucase(tokens (i)) = "PY" Then 
			tokens (i) = "$252"
		ElseIf Ucase(tokens (i)) = "KILLED" Then 
			tokens (i) = "$251" 
		ElseIf Ucase(tokens (i)) = "OBJS" Then
			tokens (i) = "$250"
		ElseIf Ucase(tokens (i)) = "LIFE" Then
			tokens (i) = "$249"
		ElseIf Ucase(tokens (i)) = "TX" then 
			tokens (i) = "$248"
		ElseIf Ucase(tokens (i)) = "TY" Then 
			tokens (i) = "$247"
		ElseIf Ucase(tokens (i)) = "TN" Then 
			tokens (i) = "$246"
		ElseIf Ucase(tokens (i)) = "HOTSPOT" Then
			tokens (i) = "$245"
		ElseIf Ucase(tokens (i)) = "HIDE_HOTSPOTS" Then 
			tokens (i) = "$240"
		ElseIf Ucase(tokens (i)) = "DONT_MAKE_FANTIES" Then
			tokens (i) = "$239"
		ElseIf Ucase(tokens (i)) = "EN_T" Then
			tokens (i) = "$238"
		ElseIf Ucase(tokens (i)) = "EN_N" Then
			tokens (i) = "$237"
		ElseIf Ucase(tokens (i)) = "EN_X" Then
			tokens (i) = "$236"
		ElseIf Ucase(tokens (i)) = "EN_Y" Then
			tokens (i) = "$235"
		ElseIf Ucase(tokens (i)) = "OPANT" Or Ucase(tokens (i)) = "O_PANT" Then
			tokens (i) = "$234"
		ElseIf Ucase(tokens(i)) = "PARAM" Then
			tokens (i) = "$233"
		ElseIf Ucase(tokens(i)) = "LEVEL" And Not (i > 0 AndAlso (LCase (tokens (i - 1)) = "to" Or LCase (tokens (i - 1)) = "entering")) Then
			tokens (i) = "$229"
		ElseIf Ucase(tokens(i)) = "SLOT_SELECTED" And Not v3100 Then
			' MK1v6 ENABLE_ITEMSET: the selected slot (read and write)
			tokens (i) = "$227"
		ElseIf Ucase(tokens(i)) = "ITEM_SELECTED" And Not v3100 Then
			' MK1v6 ENABLE_ITEMSET: the item in the selected slot (read only)
			tokens (i) = "$226"
		ElseIf Ucase(tokens(i)) = "TIMER" And (tokens (i + 1) = "=" Or (i > 0 AndAlso LCase (tokens (i - 1)) <> "set" AndAlso LCase (tokens (i - 1)) <> "on")) Then
			' TIMER as a value (MK1v6 TIMER_ENABLE). Not in SET TIMER v, l,
			' TIMER START / STOP or the TIMER OFF section header.
			tokens (i) = "$228"
		End If

		' Static identifiers
		If Ucase(tokens (i)) = "EMPTY" Then 
			tokens (i) = Trim(Str(itemEmpty))
		End If

		i = i + 1
	Wend		

	' Process to encode expressions TILE AT and BEH AT
	' TILE AT A B -> =TILE=AT=A=B, shift tokens 3 times
	' DIALOG A B C -> =DIALOG=A=B=C, shift tokens 3 times'
	i = 0: While i < uBound (tokens) And tokens (i) <> ""
		If (Ucase (tokens (i)) = "TILE" Or Ucase (tokens (i)) = "BEH") And Ucase (tokens (i + 1)) = "AT" Then
			indirec = "=" & tokens (i) & "=" & tokens (i + 2) & "=" & tokens (i + 3)
			shiftTokens i
			shiftTokens i
			shiftTokens i
			tokens (i) = indirec
		ElseIf Ucase (tokens (i)) = "DIALOG" Then
			indirec = "=" & tokens (i) & "=" & encodeSpaces (tokens (i + 1)) & "=" & encodeSpaces (tokens (i + 2)) & "=" & encodeSpaces (tokens (i + 3))
			shiftTokens i
			shiftTokens i
			shiftTokens i
			tokens (i) = indirec
		End If

		i = i + 1
	Wend

	' Process to encode expressions DIALOG'

	' Process to solve FLAG n -> $n
	' This should be made recursively so FLAG FLAG FLAG n -> $$$n

	i = 0: While i < uBound (tokens) And tokens (i) <> "" 
		indirec = ""
		While Ucase (tokens (i)) = "FLAG" And i < uBound (tokens)
			indirec = indirec & "$"
			shiftTokens i
		Wend 
		If indirec <> "" Then tokens (i) = indirec & tokens (i)

		i = i + 1
	Wend

	If debug Then debugPrintTokens
End Sub

Function correctLvalue (s As String) As Integer
	Return s <> "" And Left (s, 1) = "$"
End Function

Function isNumber (s As String) As Integer
	' there're better ways but this is safe
	Dim As Integer i
	Dim As String m 
	
	For i = 1 To Len (s)
		m = Mid (s, i, 1)
		If m < "0" Or m > "9" Then return 0 
	Next i 

	Return -1
End Function

Function isFlagIndex (s As String) As Integer
	' A flag index is either a plain number (0..254) or another
	' indirection ("$something"), which will be resolved later on.
	If Len (s) = 0 Then Return 0
	If Left (s, 1) = "$" Then Return -1
	If Not isNumber (s) Then Return 0
	If Val (s) > 254 Then Return 0
	' flags=N: flag indices must be under N (the special variables, 228 and
	' up, are not flags)
	If maxFlags > 0 And Val (s) >= maxFlags And Val (s) < 228 Then
		reportError ("Flag " & s & " out of range (flags=" & maxFlags & ") @ " & curLineNo)
	End If
	Return -1
End Function

Function correctSuBExpresion (s As String) As Integer
	If Len (s) < 2 Then Return 0
	If Left (s, 1) <> "=" Then Return 0 

	' For now we accept anything.

	Return -1	

End Function

Function isNumberOrVar (s As String) As Integer

	If correctSubExpresion (s) Then Return -1
	If correctLvalue (s) Then Return -1 
	If isNumber (s) Then Return -1

	Return 0
End Function

Function isComp (s As String) As Integer
	return s = "=" Or s = "!=" Or s = "<>" Or s = "<" Or s =">" Or s = "<=" Or s =">="
End Function

Function bankedReplace (s As String, a As String, b As String) As String
	Dim As Integer p = InStr (s, a)
	If p = 0 Then Return s
	Return Left (s, p - 1) & b & Mid (s, p + Len (a))
End Function

Sub writeAssemblyString (fOut As Integer, s As String)
	Dim As Integer i, index 
	Dim As String m

	For i = lBound (tokens) To uBound (tokens)
		tokens (i) = ""
	Next i

	' MK1v6 banked: the script lives in a RAM bank and is read through
	' script_peek / script_read_word / script_copy (low part of the binary)
	If banked Then
		s = bankedReplace (s, "XREF script_bytecode", "XREF _script_base|XREF script_peek|XREF script_read_word|XREF script_copy|XREF text_buffer128")
		s = bankedReplace (s, "ld  bc, script_bytecode", "ld  bc, (_script_base)")
		s = bankedReplace (s, "ld  hl, script_bytecode", "ld  hl, (_script_base)")
		s = bankedReplace (s, "; Read offset|ld  a, (hl)|inc hl|ld  h, (hl)|ld  l, a", "; Read offset|call script_read_word|ld  a, l")
		s = bankedReplace (s, ".read_byte|ld  hl, (script)|ld  a, (hl)|inc hl", ".read_byte|ld  hl, (script)|call script_peek|inc hl")
		If s = "._script_do" Then s = "._script_do|; No script in this level?|ld  hl, (_script_base)|ld  a, h|or  l|ret z"
		s = bankedReplace (s, "add hl, bc 				; Move after the string|push hl|ld  hl, (script)|call draw_line_of_text", _
			"ld  hl, (script)|push hl|add hl, bc 				; Move after the string|ex  (sp), hl|ld  de, text_buffer128|call script_copy|ld  hl, text_buffer128|call draw_line_of_text")
	End If

	' Break by |
	s = s & "||[FIN]"

	index = 0: For i = 1 To Len (s) 
		m = Mid (s, i, 1) 
		If m = "|" Then 
			index = index + 1 
		Else 
			tokens (index) = tokens (index) & m 
		End If 
	Next i 

	i = 0: While i < uBound (tokens) And tokens (i) <> "[FIN]"
		If tokens (i) = "" Then 	
			If fOut = 0 Then  
				Print
			Else 
				Print #fOut, ""
			End If
		ElseIf Left (tokens (i), 1) = "." Or Left (tokens (i), 1) = ";" Or (outT = GB And Right (tokens (i), 1) = ":" And InStr (tokens (i), " ") = 0) Then
			' (RGBDS's labels, "name:", also at column 0)
			If fOut = 0 Then
				Print tokens (i) 
			Else 
				Print #fOut, tokens (i)
			End If 
		Else 
			If fOut = 0 Then 
				Print "	" & tokens (i)
			Else 
				Print #fOut, "	" & tokens (i)
			End If 
		End if
		i = i + 1
	Wend
End Sub

Function readNewLine (fIn As Integer) As String
	Dim As String linea
	
	Line Input #fIn, linea 
	linea = Trim (linea, Any chr (32) + chr (9))
	curLineNo = curLineNo + 1

	'If debug Then Print curLineNo & ": " & linea

	Return linea
End Function

Function getTextOffset (text As String) As String
	Dim As String encodedText
	Dim As Integer offset, i

	' if text is empty, return &HFFFF
	If text = "" Then Return Chr(&HFF) & Chr (&HFF)

	' encode this text
	encodedText = encode5BitEsc (text, textWidth)

	' (for v3.100's interpreter's buffers: the characters, the line breaks and
	' the end)
	If Len (encodedText) > maxTextEnc Then maxTextEnc = Len (encodedText)
	If Len (text) + Len (text) \ textWidth + 2 > maxTextLen Then maxTextLen = Len (text) + Len (text) \ textWidth + 2

	' return offset
	offset = -1

	For i = 0 To textPoolIndex - 1
		If textPool (i) = encodedText Then 
			offset = textOffsets (i)
			Exit For
		End If
	Next i

	If offset = -1 Then
		' New text! store offset, add text, return offset 
		offset = lastTextOffset 
		textOffsets (textPoolIndex) = lastTextOffset 
		textPool (textPoolIndex) = encodedText

		If textdebug Then
			Print "Encoded text: " & encodedText
			Print "Pretty Print: "
			prettyPrintEncodedString encodedText
		End If

		lastTextOffset = lastTextOffset + Len (encodedText)
		textPoolIndex = textPoolIndex + 1
	End If 

	Return Chr (offset Mod 256) & Chr (offset \ 256)

End Function

Function readOnlyFlag (n As Integer) As Integer
	' v=3: writing to these would go to memory outside flags []
	If outT = ZX81 And n >= &HF2 And n <= &HF4 Then Return -1		' MOVED_TILE, MOVED_X, MOVED_Y
	Select Case n
		' TX, TY, TN, HOTSPOT, EN_N, expressions
		Case &HF8, &HF7, &HF6, &HF5, &HED, &HE8, &HE7, &HE6: Return -1
	End Select
	Return 0
End Function

Function hasAt (code As String) As Integer
	' Is there a TILE AT or a BEH AT in this bytecode?
	Return InStr (code, Chr (&HFF) & Chr (&HE8)) > 0 Or InStr (code, Chr (&HFF) & Chr (&HE7)) > 0
End Function

Function pVal (expresion As String) As String 
	Dim As String subTokens(16)
	Dim As Integer i
	Dim As String result

	If Len (expresion) > 1 And Left (expresion, 1) = "=" Then
		If debug Then Print "Parsing expresion "  & expresion
		' Special Complex Expresion
		' =BLA=BLA=BLA=...

		parseTokenizeString expresion & "=", subTokens (), "=", "#"'

		If subTokens (0) = "DIALOG" And v31 Then
			reportError ("DIALOG is not available in MK1 v3.1 @ line " & curLineNo)
			Return Chr (0)
		ElseIf subTokens (0) = "DIALOG" Then 
			result = Chr (&HFF) & Chr (&HE6) & getTextOffset (decodeSpaces (subTokens (1))) & _
				getTextOffset (decodeSpaces (subTokens (2))) & _
				getTextOffset (decodeSpaces (subTokens (3)))
			RV (&HE6) = -1: SV (&HE6) = -1: flagRead (&HE6) = -1
		ElseIf subTokens (0) = "TILE" Then  
			result = Chr (&HFF) & Chr (&HE8) & pVal(subTokens (1)) & pVal (subTokens (2))
			RV (&HE8) = -1: SV (&HE8) = -1: flagRead (&HE8) = -1
			If hasAt (Mid (result, 3)) Then nestedAt = -1
		ElseIf subTokens (0) = "BEH" Then 
			result = Chr (&HFF) & Chr (&HE7) & pVal(subTokens (1)) & pVal (subTokens (2))
			RV (&HE7) = -1: SV (&HE7) = -1: flagRead (&HE7) = -1
			If hasAt (Mid (result, 3)) Then nestedAt = -1
		Else 
			reportError ("Wrong expresion @ " & curLineNo)
			Return Chr (0)
		End If

		If debug Then Print "Result bytecode = ";: printBinStr result
		Return result

	ElseIf Len (expresion) > 1 And Left (expresion, 1) = "$" Then 
		If Not isFlagIndex (Right (expresion, Len (expresion) - 1)) Then
			reportError ("Bad flag reference '" & expresion & "' @ " & curLineNo)
			Return Chr (0)
		End If
		markFlagUse Right (expresion, Len (expresion) - 1)
		If isNumber (Right (expresion, Len (expresion) - 1)) Then flagRead (Val (Right (expresion, Len (expresion) - 1))) = -1
		Return Chr (&HFF) & pVal (Right (expresion, Len (expresion) - 1)) 
	Else
		If Len (expresion) = 0 Then
			' Empty value: zero
			Return Chr (0)
		End If

		If Not isNumber (expresion) Then
			reportError ("Wrong value '" & expresion & "' @ " & curLineNo)
			Return Chr (0)
		End If

		If Val (expresion) <= 254 Then 
			RV (Val (expresion)) = -1
			Return Chr (Val (expresion)) 
		Else 
			reportError ("Wrong value @ " & curLineNo)
			Return Chr (0)
		End If
	End If
End Function

Function lValR(expresion As String) As String 
	If Len (expresion) > 1 And Left (expresion, 1) = "$" Then 
		Return Chr (&HFF) & pVal (Right (expresion, Len (expresion) - 1)) 
	Else
		If Val (expresion) <= 254 Then 
			Return Chr (Val (expresion)) 
		Else 
			Print "Wrong value @ " & curLineNo
		End If
	End If
End Function

Function lVal (expresion As String) As String
	Dim As String value
	' Used for lValues such as $A = B, so first $ is ignored.
	If correctLvalue (expresion) Then
		If Not isFlagIndex (Right (expresion, Len (expresion) - 1)) Then
			reportError ("Bad flag reference '" & expresion & "' @ " & curLineNo)
			Return Chr (0)
		End If
		markFlagUse Right (expresion, Len (expresion) - 1)
		value = lValR (Right (expresion, Len (expresion) - 1))
		If v31 And Len (value) = 1 AndAlso v31ReadOnly (Asc (value)) Then
			reportError ("That value can only be read in " & vName & " @ line " & curLineNo & ": " & curLine)
		End If
		If outV = 3 And Not v31 And Len (value) = 1 AndAlso readOnlyFlag (Asc (value)) Then
			reportError ("Can't write to a read only variable @ " & curLineNo)
		End If
		LV (Asc (Right (value, 1))) = -1
		Return value
	Else
		reportError ("Expecting lValue @ " & curLineNo)
		Return Chr (0)
	End If
End Function

Function containerFlag (s As String) As String
	' The number of a flag: "$n" or "n" (the flag itself, not its value);
	' "$$n" is the flag whose number is in flag n.
	If Len (s) > 1 And Left (s, 1) = "$" Then Return lVal (s)
	If isNumber (s) Then Return Chr (Val (s) And 255)
	reportError ("Expecting a flag @ line " & curLineNo)
	Return Chr (0)
End Function

Function makeFlag (encoded As String) As String
	Return Chr (&HFF) & encoded
End Function

' MK1 v3.1: the conditions and actions it has
Function v31CheckCond (opcode As Integer) As Integer
	Select Case opcode
		Case &H01, &H02, &H03, &H04, &H05, &H21, &H22, &H23, &HF0: Return -1
		Case &H48, &H49, &H4A, &H4B: If Not v4x Then Return -1
		Case &H24, &H25, &H26, &H40, &H41: If vmk2 Then Return -1
	End Select
	reportError ("Condition not available in " & vName & " @ line " & curLineNo & ": " & curLine)
	Return 0
End Function

Function v31CheckAction (opcode As Integer) As Integer
	Select Case opcode
		Case &H00, &H01, &H02, &H20, &H21, &H22, &H6D, &HE0, &HE1, &HE3, &HE5, &HF0, &HF1, &HF2: Return -1
		Case &H68, &H69, &H6A: If Not v4x Then Return -1
		Case &H14, &HE2: If v4x Then Return -1
		Case &H74, &HE4, &H7D, &H80, &H81, &H82, &H83: If v45 Then Return -1
		Case &HE6: If v46 Then Return -1
		Case &H71, &H72, &H73, &H75, &H76, &H77, &H78, &H84, &H85, &H86, &HE8: If vmk2 Then Return -1
	End Select
	reportError ("Command not available in " & vName & " @ line " & curLineNo & ": " & curLine)
	Return 0
End Function

' MK1 v3.1: the special variables it has. Returns the flag number, or -1
' (and an error) if it doesn't have it.
Function v31Variable (nm As String) As Integer
	Select Case UCase (nm)
		Case "NPANT", "N_PANT": Return 254
		Case "PX": Return 253
		Case "PY": Return 252
		Case "KILLED": Return 251
		Case "OBJS": Return 250
		Case "LIFE": Return 249
		Case "TX": Return 248
		Case "TY": Return 247
		Case "TN": Return 246
		Case "HOTSPOT": Return 245
		Case "EN_T": Return 238
		Case "EN_N": Return 237
		Case "EN_X": Return 236
		Case "EN_Y": Return 235
		Case "OPANT", "O_PANT": Return 234
	End Select
	' MK1 v4.5's own
	If v45 And Not vmk2 Then
		Select Case UCase (nm)
			Case "P_INI_X": Return 223
			Case "P_INI_Y": Return 222
			Case "SHOW_COINS": Return 221
			Case "KILL_SLOWLY": Return 220
			Case "FANTIES_MOVE": Return 219
			Case "MAKE_FANTIES": Return 218
		End Select
	End If
	' MK2 v1's own
	If vmk2 Then
		Select Case UCase (nm)
			Case "TIMER": Return 228
			Case "SLOT_SELECTED": Return 227
			Case "ITEM_SELECTED": Return 226
		End Select
	End If
	reportError (UCase (nm) & " is not available in " & vName & " @ line " & curLineNo)
	Return -1
End Function

' MK1 v3.1: special variables that can only be read
Function v31ReadOnly (n As Integer) As Integer
	' (MK1 v4.5: TX and TY can be written: the player goes to that tile;
	' P_INI_X, P_INI_Y are read only)
	If vmk2 Then Return n = 248 Or n = 247 Or n = 246 Or n = 245 Or n = 237 Or n = 226
	If v45 Then Return n = 246 Or n = 245 Or n = 237 Or n = 223 Or n = 222
	Return n = 248 Or n = 247 Or n = 246 Or n = 245 Or n = 237
End Function

Function buildCond (bytecode As String) As String
	If Len (bytecode) >= 1 Then
		If v31 Then If Not v31CheckCond (Asc (Left (bytecode, 1))) Then Return ""
		If v3100 Then If Not v3100CheckCond (Asc (Left (bytecode, 1))) Then Return ""
		CU (Asc (Left (bytecode, 1))) = -1
	End If

	Return byteCode
End Function


Function buildAction (bytecode As String) As String
	If Len (bytecode) >= 1 Then
		Select Case Asc (Left (bytecode, 1))
			' (those which read an (x, y) and then something else)
			Case &H20, &H21, &HE4: If hasAt (Mid (bytecode, 2)) Then nestedAt = -1
		End Select
		If v31 Then If Not v31CheckAction (Asc (Left (bytecode, 1))) Then Return ""
		If v3100 Then If Not v3100CheckAction (Asc (Left (bytecode, 1))) Then Return ""
		AU (Asc (Left (bytecode, 1))) = -1
	End If

	Return byteCode
End Function

Sub syntaxError 
	reportError ("Syntax error at line " & curLineNo)
End Sub

Declare Function startsWith (haysTack () As String, spec As String) As Integer
#include "msc4v3100.bas"		' v=3_100: MK1 v3.100

Function processIf (linea As String) As String
	Dim As String code = ""
	Dim As String cmd
	Dim As Integer v1, v2
	Dim As Integer errBefore = errorCount
	parseScriptLine linea	

	' First of all, override IF NPANT if desired
	If fastNPant And lCase (tokens (1)) = "$254" And tokens (2) = "=" Then 
		code = buildCond (Chr(&H05) & pVal (tokens (3)))

	' Detect numeric conditions IF a OP b 
	ElseIf isNumberOrVar (tokens (1)) And isComp (tokens(2)) And isNumberOrVar (tokens (3)) Then
		Select Case tokens (2)
			Case "=" 
				' $01 A B
				code = buildCond (Chr(&H01) & pVal (tokens (1)) & pVal (tokens (3)))

			Case "<":
				' $02 A B
				code = buildCond (Chr(&H02) & pVal (tokens (1)) & pVal (tokens (3)))

			Case ">" 
				' $02 B A 
				code = buildCond (Chr(&H02) & pVal (tokens (3)) & pVal (tokens (1)))

			Case ">="
				' $03 A B
				code = buildCond (Chr(&H03) & pVal (tokens (1)) & pVal (tokens (3)))

			Case "<="
				' $03 B A
				code = buildCond (Chr(&H03) & pVal (tokens (3)) & pVal (tokens (1)))

			Case "<>", "!="
				' $04 A B
				code = buildCond (Chr(&H04) & pVal (tokens (1)) & pVal (tokens (3)))
		End Select

	Else
		cmd = lCase (tokens (1))
		Select Case cmd
			Case "true"
				code = buildCond (Chr (&HF0))

			Case "slots", "not"
				' MK1 v3.1: IF SLOTS FREE (some slot of item [] is EMPTY): $4A;
				' IF NOT SLOTS FREE (none is): $4B
				If v31 And cmd = "slots" And lCase (tokens (2)) = "free" Then
					code = buildCond (Chr (&H4A))
				ElseIf v31 And cmd = "not" And lCase (tokens (2)) = "slots" And lCase (tokens (3)) = "free" Then
					code = buildCond (Chr (&H4B))
				End If

			Case "item"
				' IF ITEM t: t is in some slot (MK1v6 ENABLE_ITEMSET)
				' $40 T
				code = buildCond (Chr (&H40) & pVal (tokens (2)))

			Case "sel_item"
				' IF SEL_ITEM t: t is in the selected slot
				' $41 T
				code = buildCond (Chr (&H41) & pVal (tokens (2)))

			Case "player"
				' Detect player conditions

				Select Case lCase (tokens (2))

					Case "in_x"
						' $21 X Y
						' Otherwise use special OPCODE 20
						code = buildCond (Chr (&H21) & pVal (tokens (3)) & pVal (tokens (4)))
					
					Case "in_y"
						' $22 X Y
						code = buildCond (Chr (&H22) & pVal (tokens (3)) & pVal (tokens (4)))
					
					Case "touches", "at"
						' $23 X Y
						code = buildCond (Chr (&H23) & pVal (tokens (3)) & pVal (tokens (4)))
					
					Case "falling"
						' $24
						code = buildCond (Chr (&H24))
		
					Case "not_falling"
						' $25
						code = buildCond (Chr (&H25))
					
					Case "not"
						' $25, written as "PLAYER NOT FALLING"
						If lCase (tokens (3)) = "falling" Then
							code = buildCond (Chr (&H25))
						End If
					
					Case "still"
						' $26
						code = buildCond (Chr (&H26))

					Case "near"
						' MK1 v3.100: IF PLAYER NEAR X, Y: 15 pixels or less from
						' (X * 16, Y * 16)
						' $27 X Y
						If v3100 Then code = buildCond (Chr (&H27) & pVal (tokens (3)) & pVal (tokens (4)))

					Case "has", "hasnt"
						' MK1 v3.1 items (not v3.2 / v6 ones)
						' IF PLAYER HAS ITEM n: $48 N; IF PLAYER HASNT ITEM n: $49 N
						If vmk2 And lCase (tokens (2)) = "has" And lCase (tokens (3)) = "item" And isNumberOrVar (tokens (4)) Then
							' MK2 v1: IF PLAYER HAS ITEM t, as IF ITEM t
							code = buildCond (Chr (&H40) & pVal (tokens (4)))
						ElseIf v31 And lCase (tokens (3)) = "item" And isNumberOrVar (tokens (4)) Then
							code = buildCond (Chr (IIf (lCase (tokens (2)) = "has", &H48, &H49)) & pVal (tokens (4)))
						End If
				End Select

				End Select

	End If

	' Note: "TILE AT" and "BEH AT" are handled as expressions (see pVal),
	' so there are no dedicated conditions for them.

	If Len (code) = 0 And errorCount = errBefore Then
		reportError ("Unknown condition @ line " & curLineNo & ": " & linea)
	End If

	Return code 
End Function

Function processCommand (linea As String) As String
	Dim As String code = ""
	Dim As String cmd, scmd 
	Dim As Integer subBinIndex, indexSize
	Dim As Integer errBefore

	parseScriptLine linea

	errBefore = errorCount

	' Detect direct numeric asignation $A = B 
	If tokens (1) = "=" Then 
		If correctLvalue (tokens (0)) And isNumberOrVar (tokens (2)) Then
			code = buildAction (Chr(&H00) & lVal (tokens(0)) & pVal (tokens (2)))
		Else
			syntaxError
		End If
	End If

	cmd = lCase (tokens (0))
	scmd = lCase (tokens (1))

	lastCommandWasTerminator = 0

	' MK1 v3.1: INC LIFE needs how much, and so on
	If v31 And (cmd = "inc" Or cmd = "dec" Or ((cmd = "add" Or cmd = "sub") And scmd <> "item")) And tokens (2) = "" Then
		reportError (UCase (cmd) & " needs a value @ line " & curLineNo & ": " & linea)
		Return ""
	End If

	' MK1 v3.100: its own commands first (some are called as MK1v6's)
	If v3100 Then If v3100Command (cmd, scmd, code) Then cmd = "": scmd = ""

	Select Case cmd
		Case "inc"
			' INC $A B
			' $01 A B
			If correctLvalue (tokens(1)) And isNumberOrVar (tokens (2)) Then
				code = buildAction (Chr(&H01) & lVal (tokens (1)) & pVal (tokens (2)))
			Else
				syntaxError
			End If

		Case "dec"
			' DEC $A B
			' $02 A B 
			If correctLvalue (tokens(1)) And isNumberOrVar (tokens (2)) Then
				code = buildAction (Chr(&H02) & lVal (tokens (1)) & pVal (tokens (2)))
			Else
				syntaxError
			End If

		Case "add"
			' First deprecated construct add flags x y -> inc $X $Y 
			If vmk2 And scmd = "item" Then
				' MK2 v1: ADD ITEM t, in the first empty slot (as SET ITEM t)
				' $75 T
				If isNumberOrVar (tokens (2)) Then
					code = buildAction (Chr (&H75) & pVal (tokens (2)))
				Else
					syntaxError
				End If
			ElseIf v31 And scmd = "item" Then
				' MK1 v3.1: ADD ITEM m, in the first EMPTY slot (nothing if none)
				' $69 M
				If isNumberOrVar (tokens (2)) Then
					code = buildAction (Chr (&H69) & pVal (tokens (2)))
				Else
					syntaxError
				End If
			ElseIf scmd = "floating" And LCase (tokens (2)) = "object" Then
				' ADD FLOATING OBJECT t, x, y (MK2 v1)
				' $84 T X Y
				If isNumberOrVar (tokens (3)) And isNumberOrVar (tokens (4)) And isNumberOrVar (tokens (5)) Then
					code = buildAction (Chr (&H84) & pVal (tokens (3)) & pVal (tokens (4)) & pVal (tokens (5)))
				Else
					syntaxError
				End If
			ElseIf scmd = "container" Then
				' ADD CONTAINER f, x, y (MK1v6 ENABLE_CONTAINERS): f is the
				' flag's number ($n or n), x, y the cell in tiles
				' $78 F X Y
				If isNumberOrVar (tokens (3)) And isNumberOrVar (tokens (4)) Then
					code = buildAction (Chr (&H78) & containerFlag (tokens (2)) & pVal (tokens (3)) & pVal (tokens (4)))
				Else
					syntaxError
				End If
			ElseIf scmd = "flags" Then 
				code = buildAction (Chr (&H01) & pVal (tokens (2)) & makeFlag (pVal (tokens (3))))

			ElseIf correctLvalue (tokens(1)) And isNumberOrVar (tokens (2)) Then
				' Alias for inc 
				code = buildAction (Chr(&H01) & lVal (tokens (1)) & pVal (tokens (2)))
			Else
				syntaxError
			End If 

		Case "sub"
			' First deprecated construct sub flags x y -> dec $X $Y 
			If scmd = "flags" Then 
				code = buildAction (Chr (&H02) & pVal (tokens (2)) & makeFlag (pVal (tokens (3))))

			ElseIf correctLvalue (tokens(1)) And isNumberOrVar (tokens (2)) Then
				' Alias for dec 
				code = buildAction (Chr(&H02) & lVal (tokens (1)) & pVal (tokens (2)))
			Else
				syntaxError
			End If '

		Case "set"
			If v31 And scmd = "slot" And Not vmk2 Then
				' MK1 v3.1: SET SLOT n = m, item [n] = m
				' $68 N M
				If tokens (3) = "=" And isNumberOrVar (tokens (2)) And isNumberOrVar (tokens (4)) Then
					code = buildAction (Chr (&H68) & pVal (tokens (2)) & pVal (tokens (4)))
				Else
					syntaxError
				End If

			ElseIf scmd = "item" Then
				' MK1v6 ENABLE_ITEMSET
				If tokens (3) = "=" And isNumberOrVar (tokens (2)) And isNumberOrVar (tokens (4)) Then
					' SET ITEM s = t: slot s holds t
					' $77 S T
					code = buildAction (Chr (&H77) & pVal (tokens (2)) & pVal (tokens (4)))
				ElseIf isNumberOrVar (tokens (2)) Then
					' SET ITEM t: t in the first empty slot (INVENTORY FULL if none)
					' $75 T
					code = buildAction (Chr (&H75) & pVal (tokens (2)))
				Else
					syntaxError
				End If

			ElseIf scmd = "timer" And tokens (2) <> "=" Then
				' SET TIMER V, LAPSE (MK1v6 TIMER_ENABLE)
				' $71 V LAPSE
				If isNumberOrVar (tokens (2)) And isNumberOrVar (tokens (3)) Then
					code = buildAction (Chr (&H71) & pVal (tokens (2)) & pVal (tokens (3)))
				Else
					syntaxError
				End If

			ElseIf scmd = "fire_zone" Or (scmd = "fire" And LCase (tokens (2)) = "zone") Then
				' SET FIRE ZONE X1, Y1, X2, Y2 (pixels)
				' SET FIRE ZONE TILES X1, Y1, X2, Y2 (tiles: numbers only)
				' (also SET_FIRE_ZONE / SET_FIRE_ZONE_TILES, as in msc3)
				' $74 X1 Y1 X2 Y2. All zero = no fire zone.
				Dim As Integer fzp = 2, fzTiles = 0
				If scmd = "fire" Then fzp = 3
				If LCase (tokens (fzp)) = "tiles" Then fzTiles = -1: fzp = fzp + 1
				If fzTiles Then
					If isNumber (tokens (fzp)) And isNumber (tokens (fzp + 1)) And isNumber (tokens (fzp + 2)) And isNumber (tokens (fzp + 3)) Then
						code = buildAction (Chr (&H74) & Chr (Val (tokens (fzp)) * 16) & Chr (Val (tokens (fzp + 1)) * 16) & Chr (Val (tokens (fzp + 2)) * 16 + 15) & Chr (Val (tokens (fzp + 3)) * 16 + 15))
					Else
						reportError ("SET FIRE ZONE TILES takes numbers @ line " & curLineNo)
					End If
				ElseIf isNumberOrVar (tokens (fzp)) And isNumberOrVar (tokens (fzp + 1)) And isNumberOrVar (tokens (fzp + 2)) And isNumberOrVar (tokens (fzp + 3)) Then
					code = buildAction (Chr (&H74) & pVal (tokens (fzp)) & pVal (tokens (fzp + 1)) & pVal (tokens (fzp + 2)) & pVal (tokens (fzp + 3)))
				Else
					syntaxError
				End If

			ElseIf scmd = "fire_zone_tiles" Then
				If isNumber (tokens (2)) And isNumber (tokens (3)) And isNumber (tokens (4)) And isNumber (tokens (5)) Then
					code = buildAction (Chr (&H74) & Chr (Val (tokens (2)) * 16) & Chr (Val (tokens (3)) * 16) & Chr (Val (tokens (4)) * 16 + 15) & Chr (Val (tokens (5)) * 16 + 15))
				Else
					reportError ("SET_FIRE_ZONE_TILES takes numbers @ line " & curLineNo)
				End If

			ElseIf scmd = "tile" Then
				' SET TILE X Y = N
				If tokens (4) = "=" And isNumberOrVar (tokens (2)) And isNumberOrVar (tokens (3)) And isNumberOrVar (tokens (5)) Then
				code = buildAction (Chr (&H20) & pVal (tokens(2)) & pVal (tokens (3)) & pVal (tokens (5)))
				Else
					syntaxError
				End If

			ElseIf scmd = "beh" Then
				' SET BEH X Y = N
				If tokens (4) = "=" And isNumberOrVar (tokens (2)) And isNumberOrVar (tokens (3)) And isNumberOrVar (tokens (5)) Then
				code = buildAction (Chr (&H21) & pVal (tokens(2)) & pVal (tokens (3)) & pVal (tokens (5)))
				Else
					syntaxError
				End If

			ElseIf correctLvalue (tokens (1)) And tokens (2) = "=" And isNumberOrVar (tokens (3)) Then
				' SET $A = B
				code = buildAction (Chr(&H00) & lVal (tokens(1)) & pVal (tokens (3)))
			Else
				syntaxError
			End If

		Case "get"
			If scmd = "item" Then
				' GET ITEM SET f
				' $30 F (lvalue)
				If correctLvalue (tokens (3)) Then
				code = buildAction (Chr (&H30) & lVal (tokens(3)))
				Else
					syntaxError
				End If
			Else
				syntaxError
			End If

		Case "print"
			If scmd = "tile" Then 
				' PRINT TILE X Y = T
				' $50 X Y T
				If tokens (4) = "=" And isNumberOrVar (tokens (2)) And isNumberOrVar (tokens (3)) And isNumberOrVar (tokens (5)) Then
				code = buildAction (Chr (&H50) & pVal (tokens (2)) & pVal (tokens (3)) & pVal (tokens (5)))
				Else
					syntaxError
				End If
			Else
				syntaxError
			End If

		Case "warp"
			If scmd = "to" And LCase (tokens (2)) = "level" And isNumberOrVar (tokens (3)) And isNumberOrVar (tokens (4)) And isNumberOrVar (tokens (5)) And isNumberOrVar (tokens (6)) Then
				' WARP TO LEVEL L, N, X, Y (MK1v6 MULTI_LEVEL)
				' $6E L N X Y
				code = buildAction (Chr (&H6E) & pVal (tokens (3)) & pVal (tokens (4)) & pVal (tokens (5)) & pVal (tokens (6)))
			ElseIf scmd = "to" And isNumberOrVar (tokens (2)) And isNumberOrVar (tokens (3))And isNumberOrVar (tokens (4)) Then
				' WARP TO N, X, Y
				' $6D N X Y
				code = buildAction (Chr (&H6D) & pVal (tokens (2)) & pVal (tokens (3)) & pVal (tokens (4)))
			Else
				syntaxError
			End If

		Case "sound"
			' SOUND N
			' $E0 N
			code = buildAction (Chr (&HE0) & pVal (tokens(1)))

		Case "show"
			' $E1
			code = buildAction (Chr (&HE1))

		Case "recharge"
			' $E2
			code = buildAction (Chr (&HE2))

		Case "swap"
			' SWAP a, b: flags a and b (or variables) swap their values (MK1 v4.x)
			' $14 A B
			If tokens (1) <> "" And tokens (2) <> "" And correctLvalue (tokens (1)) And correctLvalue (tokens (2)) Then
				code = buildAction (Chr (&H14) & lVal (tokens (1)) & lVal (tokens (2)))
			ElseIf isNumber (tokens (1)) And isNumber (tokens (2)) Then
				code = buildAction (Chr (&H14) & Chr (Val (tokens (1)) And 255) & Chr (Val (tokens (2)) And 255))
			Else
				syntaxError
			End If

		Case "text"

			If scmd = "box" Then
				' $E6 LSB MSB
				code = buildAction (Chr (&HE6)) & getTextOffset (tokens (2))

			ElseIf isNumber (tokens (1)) Then
				' TEXT n: text n of the text pool (MK1v6 TEXT_POOL_RESOURCE)
				' $7B LSB MSB
				code = buildAction (Chr (&H7B)) & Chr (Val (tokens (1)) And 255) & Chr ((Val (tokens (1)) Shr 8) And 255)

			Else
				' $E3 L <TEXT> 0
				' (MK1 v3.1: its font has no lower case letters)
				If v31 Then tokens (1) = UCase (tokens (1))
				code = buildAction (Chr (&HE3)) & Chr(1 + Len(tokens (1))) & tokens (1) & Chr (0)
			End If
				
		Case "set_fire_zone", "set_fire_zone_tiles"
			' msc3 spelling: SET_FIRE_ZONE X1, Y1, X2, Y2 / SET_FIRE_ZONE_TILES ...
			' $74 X1 Y1 X2 Y2 (see SET FIRE ZONE)
			If cmd = "set_fire_zone_tiles" Then
				If isNumber (tokens (1)) And isNumber (tokens (2)) And isNumber (tokens (3)) And isNumber (tokens (4)) Then
					code = buildAction (Chr (&H74) & Chr (Val (tokens (1)) * 16) & Chr (Val (tokens (2)) * 16) & Chr (Val (tokens (3)) * 16 + 15) & Chr (Val (tokens (4)) * 16 + 15))
				Else
					reportError ("SET_FIRE_ZONE_TILES takes numbers @ line " & curLineNo)
				End If
			ElseIf isNumberOrVar (tokens (1)) And isNumberOrVar (tokens (2)) And isNumberOrVar (tokens (3)) And isNumberOrVar (tokens (4)) Then
				code = buildAction (Chr (&H74) & pVal (tokens (1)) & pVal (tokens (2)) & pVal (tokens (3)) & pVal (tokens (4)))
			Else
				syntaxError
			End If

		Case "remove"
			' REMOVE ITEM t (MK1v6 ENABLE_ITEMSET)
			' $76 T
			If scmd = "item" And isNumberOrVar (tokens (2)) And v31 And Not vmk2 Then
				' MK1 v3.1: the first slot holding m becomes EMPTY
				' $6A M
				code = buildAction (Chr (&H6A) & pVal (tokens (2)))
			ElseIf scmd = "item" And isNumberOrVar (tokens (2)) Then
				code = buildAction (Chr (&H76) & pVal (tokens (2)))
			Else
				syntaxError
			End If

		Case "setx", "sety"
			' SETX x, SETY y (MK2 v1): the player to column x (row y), in tiles
			' $85 X, $86 Y
			If vmk2 And isNumberOrVar (tokens (1)) Then
				code = buildAction (Chr (IIf (cmd = "setx", &H85, &H86)) & pVal (tokens (1)))
			Else
				syntaxError
			End If

		Case "add_floating_object"
			' ADD_FLOATING_OBJECT t, x, y (MK2 v1): tile t floats at x, y
			' $84 T X Y
			If isNumberOrVar (tokens (1)) And isNumberOrVar (tokens (2)) And isNumberOrVar (tokens (3)) Then
				code = buildAction (Chr (&H84) & pVal (tokens (1)) & pVal (tokens (2)) & pVal (tokens (3)))
			Else
				syntaxError
			End If

		Case "add_container"
			' msc3 spelling: ADD_CONTAINER f, x, y
			If isNumberOrVar (tokens (2)) And isNumberOrVar (tokens (3)) Then
				code = buildAction (Chr (&H78) & containerFlag (tokens (1)) & pVal (tokens (2)) & pVal (tokens (3)))
			Else
				syntaxError
			End If

		Case "storage"
			' STORAGE (MK1v6 ENABLE_STORAGE)
			' $79
			code = buildAction (Chr (&H79))

		Case "speaker"
			' SPEAKER n: the next texts of this script, as speaker n
			' (0 = narrator; 255 = back to the pool's)
			' $7C N
			code = buildAction (Chr (&H7C) & pVal (tokens (1)))

		Case "redraw"
			' REDRAW: repaint the play area from the map buffer
			' $7D
			code = buildAction (Chr (&H7D))

		Case "timer"
			' MK1v6 TIMER_ENABLE
			If scmd = "start" Then
				' TIMER START: $72
				code = buildAction (Chr (&H72))
			ElseIf scmd = "stop" Then
				' TIMER STOP: $73
				code = buildAction (Chr (&H73))
			Else
				syntaxError
			End If

		Case "extern"
			If v45 Then
				' MK1 v4.5: EXTERN N, do_extern_action (N) in the game's code
				' $E4 N
				If isNumberOrVar (tokens (1)) And tokens (2) = "" Then
					code = buildAction (Chr (&HE4) & pVal (tokens (1)))
				Else
					syntaxError
				End If
			Else
				' EXTERN N M
				' $E4 N M'
				code = buildAction (Chr (&HE4) & pVal (tokens(1)) & pVal (tokens (2)))
			End If

		Case "extern_e"
			' MK2 v1: EXTERN_E N, M, do_extern_action with N in gpt and M in gpd
			' $E8 N M
			If vmk2 And isNumberOrVar (tokens (1)) And isNumberOrVar (tokens (2)) And tokens (3) = "" Then
				code = buildAction (Chr (&HE8) & pVal (tokens (1)) & pVal (tokens (2)))
			Else
				syntaxError
			End If

		Case "pause"
			' PAUSE N
			' $E5 N
			code = buildAction (Chr (&HE5) & pVal (tokens(1)))

		Case "game"
			If scmd = "over" then 
				code = buildAction (Chr (&HF1))
				lastCommandWasTerminator = -1
			Else 
				syntaxError
			End If

		Case "win"
			If scmd = "game" Then  
				code = buildAction (Chr (&HF0))
				lastCommandWasTerminator = -1
			Else 
				syntaxError
			End If

		Case "override"
			' OVERRIDE COLLISION (MK1 v4.5, in ON ENEMY HIT): the enemy
			' doesn't hurt the player this time (en_no_touch = 1)
			' $83
			If Not v45 Then
				reportError ("OVERRIDE COLLISION is not available in " & vName & " @ line " & curLineNo)
			ElseIf scmd <> "collision" Then
				syntaxError
			ElseIf curSection <> 5 Then
				reportError ("OVERRIDE COLLISION only makes sense in ON ENEMY HIT @ line " & curLineNo)
			Else
				code = buildAction (Chr (&H83))
			End If

		Case "reenter"
			' REENTER (MK1 v4.5): the screen is drawn again and its ENTERING
			' sections run again (the player stays where he is)
			' $80
			code = buildAction (Chr (&H80))

		Case "flicker"
			' FLICKER (MK1 v4.5): the player flickers (can't be hurt) a while
			' $81
			code = buildAction (Chr (&H81))

		Case "flipflop"
			' FLIPFLOP f (MK1 v4.5): flag f = 1 - flag f
			' $82 F
			If tokens (1) <> "" And correctLvalue (tokens (1)) Then
				code = buildAction (Chr (&H82) & lVal (tokens (1)))
			ElseIf isNumber (tokens (1)) Then
				code = buildAction (Chr (&H82) & Chr (Val (tokens (1)) And 255))
			Else
				syntaxError
			End If

		Case "next_level"
			' NEXT_LEVEL (MK1 v4.5): the next screen, and the player at the
			' start: INC NPANT, 1; SET PX = P_INI_X; SET PY = P_INI_Y
			If v45 Then
				code = buildAction (Chr (&H01) & lVal ("$254") & Chr (1))
				code = code & buildAction (Chr (&H00) & lVal ("$253") & pVal ("$223"))
				code = code & buildAction (Chr (&H00) & lVal ("$252") & pVal ("$222"))
			Else
				reportError ("NEXT_LEVEL is not available in " & vName & " @ line " & curLineNo)
			End If

		Case "break"
			' BREAK
			' $F2
			code = buildAction (Chr (&HF2))'
			lastCommandWasTerminator = -1

		Case "rerun"
			' RERUN
			' $F3 V
			If isNumberOrVar (tokens (1)) Then
				code = buildAction (Chr (&HF3) & pVal (tokens (1)))
				lastCommandWasTerminator = -1
			Else
				syntaxError
			End If

		Case "call"
			' CALL SUBRUTINE
			' $F4 LSB MSB 

			If jumptable Then
				' Don't index rooms in jumptable mode!
				indexSize = ENTERING_INDEX_OFFSET
			Else
				indexSize = ENTERING_INDEX_OFFSET + maxPants * 2
			End If
			' The address (LSB MSB) is filled in by resolveCalls
			If tokens (1) <> "" Then
				code = buildAction (Chr (&HF4) & Chr (0) & Chr (0))
				If code <> "" Then pendingCallName = tokens (1)
			Else
				syntaxError
			End If

	End Select 

	If Len (code) = 0 And errorCount = errBefore And Len (tokens (0)) > 0 Then
		reportError ("Unknown command @ line " & curLineNo & ": " & linea)
	End If

	Return code 
End Function

Function processCurrentSection (fIn As Integer) As String 
	Dim sectionCode As String
	Dim clausule As String
	Dim As Integer terminado
	Dim As Integer wrong
	Dim As Integer state
	Dim As String linea, lineaLc
	Dim As Integer deco(255)
	Dim As String menuHead, menuOpts
	Dim As Integer menuCount

	terminado = 0
	wrong = 0
	state = 0 			' 0 = fetching, 1 = conditions, 2 = actions, 3 = decos

	While Not terminado And Not Eof (fIn)
		linea = readNewLine (fIn)
		lineaLc = lCase (linea)

		If linea = "" Then 
			' Skip 

		ElseIf state = 4 And (lineaLc = "end" Or lineaLc = "end menu") Then
			' End of MENU: $7A F N (COND LSB MSB) * N
			clausule = clausule & Chr (&H7A) & menuHead & Chr (menuCount) & menuOpts
			AU (&H7A) = -1
			state = 2

		ElseIf state = 4 Then
			' OPTION "text" [IF $f]
			If Left (linea, 1) <> "#" Then
				parseScriptLine linea
				If lCase (tokens (0)) <> "option" Or tokens (1) = "" Then
					reportError ("Expecting OPTION @ line " & curLineNo)
				ElseIf menuCount = 8 Then
					reportError ("Too many options (8 max) @ line " & curLineNo)
				Else
					If lCase (tokens (2)) = "if" Then
						If Len (tokens (3)) > 1 And Left (tokens (3), 1) = "$" And isNumber (Mid (tokens (3), 2)) Then
							menuOpts = menuOpts & Chr (Val (Mid (tokens (3), 2)))
						Else
							reportError ("OPTION ... IF takes a flag ($n or %ALIAS) @ line " & curLineNo)
						End If
					Else
						menuOpts = menuOpts & Chr (&HFF)
					End If
					menuOpts = menuOpts & getTextOffset (tokens (1))
					menuCount = menuCount + 1
				End If
			End If

		ElseIf (v31 Or v3100) And state = 2 And Len (lineaLc) > 5 And Left (lineaLc, 5) = "menu " Then
			reportError ("Not available in " & IIf (v3100, "MK1 v3.100", "MK1 v3.1") & " @ line " & curLineNo & ": " & linea)

		ElseIf state = 2 And Len (lineaLc) > 5 And Left (lineaLc, 5) = "menu " Then
			' MENU $f: the option chosen goes to flag f (255 if cancelled)
			parseScriptLine linea
			menuHead = containerFlag (tokens (1))
			menuOpts = "": menuCount = 0
			state = 4

		ElseIf lineaLc = "end" Or lineaLc = "end if" Or (state = 3 And (lineaLc = "end decorations" Or lineaLc = "end decos")) Then
			' If we are fetching -> this section has ended.
			' If we are reading conditions -> wrong
			' If we are reading actions -> this clausule has ended.
			' If we are reading decos -> decos ended.
			If state = 0 Then 
				terminado = -1
			ElseIf state = 1 Then 
				wrong = -1: terminado = -1
				reportError ("Unexpected END @ line " & curLineNo)
			ElseIf state = 3 Then 
				' End decos
				clausule = clausule & Chr (&HFF)

				' Back to read actions
				state = 2

				If debug Then Print "Stopped parsing decos"
			Else

				' Write  END to current clausule
				' New: Only add &HFF if last commaand was NOT a terminator
				If Not lastCommandWasTerminator Then
					clausule = clausule & Chr (&HFF)
				End If

				' (its length is a byte, and 0xFF is the end of the section)
				If Len (clausule) + 1 >= 255 Then
					reportError ("Clause too long (" & Len (clausule) & " bytes) @ line " & curLineNo)
					wrong = -1
				End If

				' Write current clausule
				sectionCode = sectionCode & Chr (Len (clausule) + 1) & clausule
				
				' New clausule
				clausule = ""
				
				' Back to fetching
				state = 0
			End If 

		ElseIf lineaLc = "then" Then
			' If we are fetching or reading actions -> wrong
			' Else  change to state 2
			If state = 1 Then 
				' Write FF to signal "end of section" to the interpreter
				clausule = clausule & Chr (&HFF)

				state = 2
				lastCommandWasTerminator = 0
			Else 
				wrong = -1: terminado = -1
				reportError ("Unexpected THEN @ line " & curLineNo)
			End If

		ElseIf Len (lineaLc) > 3 And Left (lineaLc, 3) = "if " Then 
			' Only valid when fetching or reading conditions
			If state = 2 Then 
				wrong = -1: terminado = -1
				reportError ("Unexpected IF @ line " & curLineNo)
			Else 
				state = 1

				' Process IF
				clausule = clausule & processIf (linea)
			End If

		ElseIf lineaLc = "decos" Or lineaLc = "decorations" Then
			' Only valid when reading actions
			If state = 2 Then 
				state = 3
				clausule = clausule & Chr (&H22)
				AU (&H22) = -1
				If debug Then Print "Began parsing decos"

			Else
				wrong = -1: terminado = -1
				reportError ("Unexpected DECOS @ line " & curLineNo)
			End If
		Else
			If state = 3 Then 
				' Read & add a decoration
				parseCoordinatesString linea, deco ()
				' (MK1 v3.1: x 0-14, y 0-9, tile 0-254)
				If v31 And (deco (0) < 0 Or deco (0) > 14 Or deco (1) < 0 Or deco (1) > 9 Or deco (2) < 0 Or deco (2) > 254) Then
					wrong = -1: terminado = -1
					reportError ("Wrong decoration (x 0-14, y 0-9, tile 0-254) @ line " & curLineNo & ": " & linea)
				End If
				clausule = clausule & Chr (deco (2) And &HFF) & Chr ((deco(1) And &HF) * 16 + (deco (0) And &HF))
				If debug Then Print "Parsed deco " & deco (0) & " " & deco (1) & " " & deco (2)

			ElseIf state = 2 Then
				' Commands
				If lastCommandWasTerminator Then
					Print "Warning! unreachable code @ " & curLineNo
				End If
				pendingCallName = ""
				Dim As Integer before = Len (clausule)
				clausule = clausule & processCommand (linea)
				If pendingCallName <> "" Then
					' Its LSB in the section: what is there already, the clause's
					' length byte, what the clause has before it, the opcode
					secFixName (secFixCount) = pendingCallName
					secFixOff (secFixCount) = Len (sectionCode) + 1 + before + 1
					secFixCount = secFixCount + 1
					pendingCallName = ""
				End If

			ElseIf Left (linea, 1) <> "#" Then 
				wrong = -1: terminado = -1
				reportError ("Unexpected command @ line " & curLineNo)

			Else 
				' ignoring comment

			End If
		End If
	Wend

	' End of section code.
	sectionCode = sectionCode & Chr (&HFF)

	Return sectionCode 
End Function

Function startsWith (haysTack () As String, spec As String) As Integer 
	Dim as String specTokens (uBound (tokens))
	Dim as Integer i 

	parseTokenizeString spec, specTokens (), "", ""

	While i < uBound(tokens) And specTokens (i) <> ""
		If tokens (i) <> specTokens (i) Then Return 0

		i = i + 1
	Wend

	Return -1
End Function 

Sub writeToSectBinary (section As String)
	Dim As Integer i 

	For i = 0 To secFixCount - 1
		fixName (fixCount) = secFixName (i)
		fixPos (fixCount) = sectBinIdx + secFixOff (i)
		fixCount = fixCount + 1
	Next i
	secFixCount = 0

	For i = 1 To Len (section) 	
		sectBinary (sectBinIdx) = Asc (Mid (section, i, 1))
		sectBinIdx = sectBinIdx + 1
	Next i
End Sub 

' The CALLs' addresses, once the index is written: the SUB's offset in the
' bytecode, after the index (indexSize entries) of the script (or level)
' that starts at mainBinary (binBase)
Sub resolveCalls (binBase As Integer, indexSize As Integer)
	Dim As Integer i, a
	For i = 0 To fixCount - 1
		a = getSubAddressByName (fixName (i))
		If a < 0 Then
			reportError ("Unknown SUB " & fixName (i))
			a = 0
		End If
		a = a + indexSize * 2
		mainBinary (binBase + indexSize * 2 + fixPos (i)) = a And &HFF
		mainBinary (binBase + indexSize * 2 + fixPos (i) + 1) = a \ 256
	Next i
	fixCount = 0: secFixCount = 0
End Sub

Sub WriteToMainBin (b As uByte)
	mainBinary (mainBinIdx) = b
	mainBinIdx = mainBinIdx + 1
End Sub

' MK2 v1, END_OF_LEVEL: the level's index (its sections' offsets, from the
' start of the level) and its sections go after the levels before it; and
' a new level starts
Sub mk2FinishLevel ()
	Dim As Integer i, indexSize
	If mk2Levels = 0 Then mainBinIdx = 0
	mk2LevelOffs (mk2Levels) = mainBinIdx
	indexSize = hdrSize + maxPants * 2
	For i = 0 To indexSize - 1
		If sectOffs (i) < 0 Then
			sectOffs (i) = 0
		Else
			sectOffs (i) = sectOffs (i) + indexSize * 2
		End If
		WriteToMainBin sectOffs (i) Mod 256
		WriteToMainBin sectOffs (i) \ 256
	Next i
	For i = 0 To sectBinIdx - 1
		WriteToMainBin sectBinary (i)
	Next i
	resolveCalls mk2LevelOffs (mk2Levels), indexSize
	Print "Level " & mk2Levels & ": " & (mainBinIdx - mk2LevelOffs (mk2Levels)) & " bytes"
	mk2Levels = mk2Levels + 1
	sectBinIdx = 0
	For i = 0 To uBound (sectOffs)
		sectOffs (i) = -1
	Next i
End Sub

Sub processScript (fIn As Integer)
	Dim As String linea
	Dim As String sectionBytecode
	Dim As Integer section, i
	Dim As Integer listToken, cError
	Dim As Integer sectOffset
	Dim As String listRooms (127)
	Dim As Integer indexSize

	sectBinIdx = 0
	subInfoIdx = 0
	fixCount = 0: secFixCount = 0
	
	For i = 0 To uBound (sectOffs)
		sectOffs (i) = -1
	Next i

	While Not Eof (fIn) 
		linea = readNewLine (fIn)
		parseTokenizeString lcase (linea), tokens (), ",_()[]", "#"

		' MK1 v3.100: "ON PLAYER KILLS ENEMY" is "PLAYER KILLS ENEMY"
		If (v3100 Or outT = ZX81) And tokens (0) = "on" Then shiftTokens 0
		
		If linea <> "" And tokens (0) <> "" Then
			If debug Then 
				Print "==========================================" 
				Print "LINEA " & linea
				debugPrintTokens
			End If

			For i = 0 To uBound (listRooms) 
				listRooms (i) = ""
			Next i
			cError = 0

			If vmk2 And startsWith (tokens (), "end of level") Then
				' MK2 v1: the level's scripts end here
				mk2FinishLevel

			ElseIf tokens (0) = "rooms" Then 
				' ROOMS = N
				maxPants = Val(tokens (2))

			ElseIf tokens (0) = "alias" Then 
				' ALIAS %A = B
				' Needs reparsing
				parseTokenizeString lcase (linea), tokens (), ",()[]", "#"

				If Len (tokens (1)) > 0 And Left (tokens (1), 1) = "%" Then tokens (1) = Right (tokens (1), Len (tokens (1)) - 1)
				If Len (tokens (1)) > 0 And tokens (2) = "=" And isNumber (tokens (3)) Then
					aliases (Val (tokens (3))) = lCase (tokens (1))
					If debug Then Print "Set alias %" & tokens (1) & " for flag $" & tokens (3)
				Else
					If v31 Then
						Print "Wrong alias definition at " & curLineNo
					Else
						reportError ("Wrong alias definition at line " & curLineNo)
					End If
				End If

			ElseIf tokens(0) = "noindexed" Then 
				noIndexed = -1
				If debug Then Print "No indexed script. Beware!"

			ElseIf tokens(0) = "fastnpant" Then 
				fastNPant = -1
				If debug Then Print "IF NPANT = N will generate its own opcode!"

			ElseIf v31 And (tokens (0) = "sub" Or startsWith (tokens (), "item slot")) Then
				reportError ("Not available in MK1 v3.1 @ line " & curLineNo & ": " & linea)

			ElseIf startsWith (tokens (), "item slot") And tokens (2) = "=" And isNumber (tokens (3)) Then
				If debug Then Print "Item slot set to " & Val (tokens (3))
				itemSlot = Val (tokens (3))

			ElseIf startsWith (tokens (), "item empty") And tokens (2) = "=" And isNumber (tokens (3)) Then
				If debug Then Print "Item empty set to " & Val (tokens (3))
				itemEmpty = Val (tokens (3))

			ElseIf startsWith (tokens (), "text width") And tokens (2) = "=" And isNumber (tokens (3)) Then 
				If debug Then Print "Text width set to " & Val (tokens (3))
				If forcedTextWidth = 0 Then textWidth = Val (tokens (3))

			ElseIf startsWith (tokens (), "define text") And v46 Then
				' MK1 v4.6: DEFINE TEXT NAME "TEXT": a text of the pool with a
				' name, for the game's code (cutscenes): texts.h has
				' #define TEXT_NAME offset
				If tokens (2) = "" Or tokens (3) = "" Then
					syntaxError
				Else
					Dim As String o = getTextOffset (tokens (3))
					namedTexts = namedTexts & "#define TEXT_" & UCase (tokens (2)) & Chr (9) & (Asc (o, 1) + 256 * Asc (o, 2)) & Chr (10)
				End If

			ElseIf tokens (0) = "sub" Then

				' Subroutines are added to the main binary in order, 
				' their base address remembered and used in `call` commands.

				' The name whole: here "_" is not a separator (as in CALL)
				parseTokenizeString lcase (linea), tokens (), ",()[]", "#"

				If tokens (1) <> "" Then

					Print "Adding Sub " & tokens (1) & " @ " & sectBinIdx
					addSubInfo tokens(1), sectBinIdx

					' Parse sub
					sectionBytecode = processCurrentSection (fIn)
					If debug Then Print "Sub Bytecode: ";: printBinStr sectionBytecode

					' Write to binary
					writeToSectBinary sectionBytecode

				Else
					Print "Nameless sub at " & curLineNo
				End If

			Else
				If startsWith (tokens (), "entering screen") Or startsWith (tokens (), "press fire at screen") Then 
					' Find comma separated list
					If tokens (0) = "entering" Then 
						listToken = 2 
						sectOffset = entOff
					Else 
						listToken = 4
						sectOffset = fireOff
					End If
					roomSectionsUsed = -1

					' Now adjust. 
					' Enter is ENTERING_INDEX_OFFSET + N * 2
					' Fire is PRESS_FIRE_INDEX_OFFSET + N * 2
					i = 0: While i + listToken < uBound (tokens) And tokens (i + listToken) <> ""
						listRooms (i) = tokens (i + listToken)
						If isNumber (listRooms (i)) Then 
							listRooms (i) = Str (Val (listRooms (i)) * 2 + sectOffset)
						End If
						i = i + 1
					Wend
				Else
					' Special sections
					section = -1

					If v45 AndAlso (startsWith (tokens (), "on enemy hit") Or startsWith (tokens (), "enemy hit") Or startsWith (tokens (), "on enemy touched") Or startsWith (tokens (), "enemy touched")) Then
						' MK1 v4.5: ON ENEMY HIT, an enemy is hurting the player
						section = 5
						hasEnemyHit = -1

					ElseIf startsWith (tokens (), "entering game") Then
						section = 0

					ElseIf startsWith (tokens (), "entering any") Then 
						section = 1
					
					ElseIf startsWith (tokens (), "press fire at any") Then
						section = 2
					
					ElseIf startsWith (tokens (), "player got something") Or (v45 AndAlso startsWith (tokens (), "player gets coin")) Then
						section = 3
					
					ElseIf startsWith (tokens (), "player kills enemy") Then 
						section = 4

					ElseIf startsWith (tokens (), "special tile touched") Then
						section = 5
					
					ElseIf startsWith (tokens (), "enemy touched") Then
						section = 8

					ElseIf startsWith (tokens (), "entering level") Then
						' MK1v6 MULTI_LEVEL: runs after the level is loaded
						section = 7

					ElseIf startsWith (tokens (), "inventory full") Or startsWith (tokens (), "inventory_full") Then
						' MK1v6 ENABLE_ITEMSET: SET ITEM found no empty slot
						section = 9

					ElseIf startsWith (tokens (), "timer off") Or startsWith (tokens (), "on timer off") Or startsWith (tokens (), "on_timer_off") Then
						' MK1v6 TIMER_ENABLE: ON TIMER OFF, when the timer hits 0
						section = 6

					End If

					If v3100 Then
						' MK1 v3.100: v=3's, and its own in MK1v6's places
						If section = 6 Or section = 7 Or section = 9 Then section = -1
						If section < 0 Then section = v3100Section ()
						If section >= 0 Then sectUsed (section) = -1
					End If

					If outT = ZX81 Then
						' MK1_81: v3.2's, and MK1 v3.100's TILE PUSHED
						If section = 6 Or section = 7 Or section = 9 Then section = -1
						If section < 0 Then section = v3100Section ()
						If section = 6 Or section = 9 Then section = -1
						If section < 0 Then
							reportError ("Section not available in the ZX81 @ line " & curLineNo & ": " & linea)
							cError = -1
						End If
					End If

					If vmk2 Then
						' MK2 v1: ENTERING GAME (0), ENTERING ANY (1), PRESS FIRE AT
						' ANY (2), PLAYER KILLS ENEMY (4), ON TIMER OFF (6)
						If section < 0 Or section = 3 Or section = 5 Or section > 6 Then
							reportError ("Section not available in " & vName & " @ line " & curLineNo & ": " & linea)
							section = -1
							cError = -1
						End If
					ElseIf v45 Then
						' MK1 v4.5: those, PLAYER GETS COIN (3), PLAYER KILLS
						' ENEMY (4) and ON ENEMY HIT (5, above)
						If section < 0 Or section > 5 Or (section = 5 And Not hasEnemyHit) Then
							reportError ("Section not available in " & vName & " @ line " & curLineNo & ": " & linea)
							section = -1
							cError = -1
						End If
					ElseIf v31 Then
						' MK1 v3.1: ENTERING GAME (0), ENTERING ANY (1) and PRESS
						' FIRE AT ANY (2) only; 3 is not used
						If section < 0 Or section > 2 Then
							reportError ("Section not available in MK1 v3.1 @ line " & curLineNo & ": " & linea)
							section = -1
							cError = -1
						End If
					End If
					If v31 And section < 0 And Not cError Then
						reportError ("Unknown section @ line " & curLineNo & ": " & linea)
						cError = -1
					End If

					listRooms (0) = Str(section)
					listRooms (1) = ""
				End If

				' Write current binary address to index
				i = 0: While i < uBound (listRooms) And listRooms (i) <> ""
					If isNumber (listRooms (i)) Then
						section = Val (listRooms (i))
						If debug Then Print "Adding " & sectBinIdx & " @ sect " & section
						sectOffs (section) = sectBinIdx
					Else
						If v31 Then
							Print "Wrong section at " & curLineNo
						Else
							reportError ("Wrong section at line " & curLineNo)
						End If
						cError = -1
					End If

					i = i + 1
				Wend

				If Not cError Then 
					' Parse current section
					curSection = Val (listRooms (0))
					sectionBytecode = processCurrentSection (fIn)
					If debug Then Print "Bytecode: ";: printBinStr sectionBytecode

					' Write to binary
					writeToSectBinary sectionBytecode
				End If
			End If
		End If
	Wend

	' MK2 v1 with levels (END_OF_LEVEL): every level is in mainBinary
	' already (what is after the last one, a level too)
	If vmk2 And mk2Levels > 0 Then
		If sectBinIdx > 0 Then mk2FinishLevel
		Print "Levels: " & mk2Levels & ", " & mainBinIdx & " bytes"
		Exit Sub
	End If

	' Output binary = index with adjusted offsets, then main binary 
	' Index size = 2 * (16 + max_pants). Also write index

	mainBinIdx = 0

	If maxPants = 0 And noIndexed = 0 Then Print "WARNING! undefined # of rooms! The script won't work!"

	If jumptable Then
		' Don't index rooms in jumptable mode!
		indexSize = hdrSize
	Else
		indexSize = hdrSize + maxPants * 2
	End If

	' Sections of screens the index doesn't have would be lost
	If Not v31 And Not jumptable Then
		For i = indexSize To uBound (sectOffs)
			If sectOffs (i) >= 0 Then
				reportError ("section for screen " & ((i - hdrSize) \ 2) & " but ROOMS = " & maxPants)
				sectOffs (i) = -1
			End If
		Next i
	End If

	For i = 0 To indexSize - 1
		If sectOffs (i) < 0 Then 
			sectOffs (i) = 0 
		Else 
			sectOffs (i) = sectOffs (i) + indexSize * 2
		End If
		' (v3.100: the number of screens, so the interpreter doesn't read past
		' the index)
		If v3100 And i = IDX_ROOMS Then sectOffs (i) = maxPants
		WriteToMainBin sectOffs (i) Mod 256
		WriteToMainBin sectOffs (i) \ 256
	Next i 

	Print "Index section: " & mainBinIdx & " bytes"

	' Copy binary
	For i = 0 To sectBinIdx - 1
		WriteToMainBin sectBinary (i)
	Next i

	Print "Bytecode section: " & sectBinIdx & " bytes"

	resolveCalls 0, indexSize

End Sub

Sub writeScript (fName As String)
	Dim As Integer i, fOut 

	fOut = FreeFile
	Kill fName
	Open fName For Binary As #fOut

	For i = 0 To mainBinIdx - 1
		Put #fOut, , mainBinary (i)
	Next i 

	Print "Wrote " & mainBinIdx & " bytes to " & fName
	Close fOut

	If mainBinIdx > maxScriptSize Then maxScriptSize = mainBinIdx
End Sub

Sub writeTexts (fName As String)
	Dim As Integer i, j, fOut, adjustedOffset, binSize
	Dim As uByte d

	fOut = FreeFile
	Kill fName
	Open fName for Binary As #fOut 

	binSize = 0

	' Write index
	'For i = 0 To textPoolIndex - 1
	'	adjustedOffset = 2 * textPoolIndex + textOffsets (i)
	'	d = adjustedOffset Mod 256: Put #fOut, , d
	'	d = adjustedOffset \ 256: Put #fOut, , d
	'	binSize = binSize + 2
	'Next i

	' Write texts
	For i = 0 To textPoolIndex - 1
		For j = 1 To Len (textPool (i))
			d = Asc (Mid (textPool (i), j, 1)): Put #fOut, , d
		Next j
		binSize = binSize + Len (textPool (i))
	Next i 

	Print "Wrote " & binSize & " bytes to " & fName
	Close fOut
End Sub

' ----------------------------------------------------------------------------
' MK1 v3.1: the interpreter, a z88dk 1.10 header (C and #asm) with the
' bytecode of the (last) script. Labels start with msc_. No quotes or
' apostrophes inside #asm: zcpp reads it.
'
' The engine has: flags, item [MAX_ITEMS], n_pant, o_pant, p_px, p_py,
' p_killed, p_objs, p_life, hotspot_t, _en_t, _en_x, _en_y, gpit (EN_N),
' map_buff, map_attr, set_cell (gpx, gpy, _t), play_sfx (gpt), print_str
' (gp_gen, _x, _y, _c) with TEXT_X, TEXT_Y, TEXT_A, and SPUpdateNow.
' It gets: script_n, script_result, script_do (), MSC_SCRIPT, MSC_EMPTY.
' ----------------------------------------------------------------------------

Dim Shared As Integer v31Out

Sub v31W (s As String)
	Dim As Integer i
	Dim As String l = ""
	For i = 1 To Len (s)
		If Mid (s, i, 1) = "|" Then
			Print #v31Out, l: l = ""
		Else
			l = l & Mid (s, i, 1)
		End If
	Next i
	Print #v31Out, l
End Sub

' A special variable as an rvalue: cp n, then a = its value
Sub v31RV (n As Integer, src As String, nm As String)
	If RV (n) Then v31W (Chr (9) & "cp " & n & Chr (9) & Chr (9) & "; " & nm & "|" & Chr (9) & "jr nz, msc_rv_" & n & "|" & Chr (9) & "ld a, (" & src & ")|" & Chr (9) & "ret|.msc_rv_" & n)
End Sub

' A special variable as an lvalue: cp n, then hl = its address
Sub v31LV (n As Integer, src As String, nm As String)
	If LV (n) Then v31W (Chr (9) & "cp " & n & Chr (9) & Chr (9) & "; " & nm & "|" & Chr (9) & "jr nz, msc_lv_" & n & "|" & Chr (9) & "ld hl, " & src & "|" & Chr (9) & "ret|.msc_lv_" & n)
End Sub

' Tabs: lines written as "op args" get one
Function v31T (s As String) As String
	Dim As String r = "", l = ""
	Dim As Integer i
	s = s & "|"
	For i = 1 To Len (s)
		If Mid (s, i, 1) = "|" Then
			If Left (l, 1) = "." Or Left (l, 1) = ";" Then r = r & l Else r = r & Chr (9) & l
			r = r & "|": l = ""
		Else
			l = l & Mid (s, i, 1)
		End If
	Next i
	Return Left (r, Len (r) - 1)
End Function

Sub writeV31Interpreter (fName As String)
	Dim As Integer i, j
	Dim As String l

	v31Out = FreeFile
	Open fName For Output As #v31Out

	If vmk2 Then
		v31W ("// msc.h - the script and its interpreter, for MK2 v1, ZX or CPC")
		v31W ("// Made by msc4 (v=mk2v1) from the script: do not edit, it is rewritten")
	ElseIf v46 Then
		v31W ("// msc.h - the script and its interpreter, for MK1 v4.6 (Ramiro Engine), ZX or CPC")
		v31W ("// Made by msc4 (v=4.6) from the script: do not edit, it is rewritten")
	ElseIf v45 Then
		v31W ("// msc.h - the script and its interpreter, for MK1 v4.5 (La Churrera), ZX or CPC")
		v31W ("// Made by msc4 (v=4.5) from the script: do not edit, it is rewritten")
	ElseIf v4x Then
		v31W ("// msc.h - the script and its interpreter, for MK1 v4.x (La Churrera), ZX or CPC")
		v31W ("// Made by msc4 (v=4.X) from the script: do not edit, it is rewritten")
	Else
		v31W ("// msc.h - the script and its interpreter, for MK1 v3.1 (La Churrera)")
		v31W ("// Made by msc4 (v=3.1) from the script: do not edit, it is rewritten")
	End If
	v31W ("// on every build.")
	v31W ("")
	v31W ("#define MSC_SCRIPT")
	If hasEnemyHit Then v31W ("#define MSC_ENEMY_HIT" & Chr (9) & Chr (9) & "// ON ENEMY HIT: the engine runs section 5")
	If AU (&H22) Then v31W ("#define MSC_DECORATIONS" & Chr (9) & Chr (9) & "// The engine paints them: draw_decorations ()")
	If textPoolIndex > 0 Then v31W ("#define MSC_TEXTS" & Chr (9) & Chr (9) & Chr (9) & "// Texts (TEXT BOX, DEFINE TEXT): run_text_box (offset)")
	If Not v4x Then v31W ("#define MSC_EMPTY " & itemEmpty & Chr (9) & Chr (9) & "// An empty slot of item []")
	v31W ("")
	If vmk2 Then
		v31W ("unsigned char script_n;" & Chr (9) & Chr (9) & "// The section: 0 ENTERING GAME, 1 ENTERING ANY,")
		v31W ("" & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & "// 2 PRESS FIRE AT ANY, 4 PLAYER KILLS ENEMY, 6 ON")
		v31W ("" & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & "// TIMER OFF, 8 + 2n ENTERING SCREEN n, 9 + 2n PRESS")
		v31W ("" & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & "// FIRE AT SCREEN n")
		v31W ("#define MSC_SCREENS_AT" & Chr (9) & "8" & Chr (9) & "// (the engine checks it is its index)")
	ElseIf v45 Then
		v31W ("unsigned char script_n;" & Chr (9) & Chr (9) & "// The section: 0 ENTERING GAME, 1 ENTERING ANY,")
		v31W ("" & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & "// 2 PRESS FIRE AT ANY, 3 PLAYER GETS COIN, 4 PLAYER")
		v31W ("" & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & "// KILLS ENEMY, 5 ON ENEMY HIT, 6 + 2n ENTERING SCREEN n,")
		v31W ("" & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & "// 7 + 2n PRESS FIRE AT SCREEN n")
		v31W ("#define MSC_SCREENS_AT" & Chr (9) & "6" & Chr (9) & "// (the engine checks it is its index)")
	Else
		v31W ("unsigned char script_n;" & Chr (9) & Chr (9) & "// The section: 0 ENTERING GAME, 1 ENTERING ANY,")
		v31W ("" & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & "// 2 PRESS FIRE AT ANY, (3 none), 4 + 2n ENTERING")
		v31W ("" & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & Chr (9) & "// SCREEN n, 5 + 2n PRESS FIRE AT SCREEN n")
	End If
	v31W ("unsigned char script_result;" & Chr (9) & "// 1 WIN GAME, 2 GAME OVER")
	v31W ("")
	If mk2Levels > 0 Then
		' MK2 v1, levels: where each level's scripts start, from msc_base
		v31W ("// The levels' scripts (END_OF_LEVEL): level n's start at msc_base +")
		v31W ("// msc_levels [n]; the engine puts that in script_base")
		v31W ("#define MSC_LEVELS" & Chr (9) & mk2Levels)
		Dim As String lo = ""
		For i = 0 To mk2Levels - 1
			If i > 0 Then lo = lo & ", "
			lo = lo & mk2LevelOffs (i)
		Next i
		v31W ("unsigned int msc_levels [] = { " & lo & " };")
		v31W ("unsigned int script_base;")
		v31W ("extern unsigned int msc_base;")
		v31W ("")
	End If
	v31W ("#asm")
	v31W ("; " & mainBinIdx & " bytes: the index (" & (hdrSize + maxPants * 2) * 2 & "), then the sections")
	If mk2Rampage And AU (&H22) Then reportError ("DECORATIONS can not be read from a RAM page (rampage)")
	If mk2Rampage Then
		' (the bytecode is the .bin, that the build puts at 0xC000 of RAM
		' page SCRIPT_PAGE: the engine reads it with msc_paged_read)
		v31W ("; (in RAM page SCRIPT_PAGE, at 0xC000: msc_paged_read reads it)")
		v31W (Chr (9) & "defc msc_bytecode = 0xC000")
	Else
		v31W (".msc_bytecode")
	End If
	For i = 0 To mainBinIdx - 1 Step 16
		If mk2Rampage Then Exit For
		l = Chr (9) & "defb "
		For j = i To i + 15
			If j < mainBinIdx Then
				If j > i Then l = l & ", "
				l = l & mainBinary (j)
			End If
		Next j
		v31W (l)
	Next i
	v31W (".msc_ptr" & Chr (9) & "defw 0|.msc_skip" & Chr (9) & "defw 0")
	If mk2Levels > 0 Then v31W ("._msc_base" & Chr (9) & "defw msc_bytecode")
	If textPoolIndex > 0 Then v31W ("; The texts, 5 bits a character|		XDEF	msc_texts|.msc_texts|		BINARY " & Chr (34) & textBinName & Chr (34))
	v31W (".msc_tx" & Chr (9) & "defb 0|.msc_ty" & Chr (9) & "defb 0|.msc_tn" & Chr (9) & "defb 0")
	v31W (".msc_x" & Chr (9) & "defb 0")
	If mk2Rampage And AU (&HE3) Then v31W ("; TEXT: its string, copied out of the RAM page|.msc_str" & Chr (9) & "defs 64")
	If v45 And (LV (248) Or LV (247)) Then v31W (".msc_tx0" & Chr (9) & "defb 0|.msc_ty0" & Chr (9) & "defb 0")
	v31W ("#endasm")
	v31W ("")
	v31W ("// Runs section script_n, if there is one")
	v31W ("void script_do (void) {")
	v31W ("#asm")

	' TX, TY, TN: where the middle of the player is
	v31W (v31T ("; TX, TY: the tile under the middle of the player, TN, its tile"))
	v31W (v31T ("ld a, (_p_px)|add a, 8|srl a|srl a|srl a|srl a|ld (msc_tx), a"))
	v31W (v31T ("ld a, (_p_py)|add a, 8|srl a|srl a|srl a|srl a|ld (msc_ty), a"))
	v31W (v31T ("ld b, a|add a, a|add a, a|add a, a|add a, a|sub b|ld hl, msc_tx|add a, (hl)|ld e, a|ld d, 0|ld hl, _map_buff|add hl, de|ld a, (hl)|ld (msc_tn), a"))
	If v45 And (LV (248) Or LV (247)) Then
		' TX, TY written: the player goes to that tile (after the section)
		v31W (v31T ("; TX and TY can be written: then the player goes to that tile|ld a, (msc_tx)|ld (msc_tx0), a|ld a, (msc_ty)|ld (msc_ty0), a|call msc_main"))
		v31W (v31T ("ld a, (msc_tx)|ld hl, msc_tx0|cp (hl)|jr z, msc_tx_same|add a, a|add a, a|add a, a|add a, a|ld (_p_px), a|.msc_tx_same"))
		v31W (v31T ("ld a, (msc_ty)|ld hl, msc_ty0|cp (hl)|ret z|add a, a|add a, a|add a, a|add a, a|ld (_p_py), a|ret|.msc_main"))
	End If
	v31W (v31T ("; The section: index [script_n], 0 if none"))
	If mk2Levels > 0 Then
		v31W (v31T ("ld a, (_script_n)|ld l, a|ld h, 0|add hl, hl|ld bc, (_script_base)|add hl, bc"))
	Else
		v31W (v31T ("ld a, (_script_n)|ld l, a|ld h, 0|add hl, hl|ld bc, msc_bytecode|add hl, bc"))
	End If
	If mk2Rampage Then
		v31W (v31T ("call msc_paged_read|ld e, a|inc hl|call msc_paged_read|ld d, a|ex de, hl|ld a, h|or l|ret z|add hl, bc|ld (msc_ptr), hl"))
	Else
		v31W (v31T ("ld a, (hl)|inc hl|ld h, (hl)|ld l, a|or h|ret z|add hl, bc|ld (msc_ptr), hl"))
	End If

	v31W (v31T (".msc_loop|; A clause: its size (0xFF ends the section), then conditions"))
	v31W (v31T ("ld hl, (msc_ptr)|push hl|call msc_read_byte|ld c, a|ld b, 0|pop hl|add hl, bc|ld (msc_skip), hl|cp 0xFF|ret z"))
	v31W (v31T (".msc_cond|call msc_read_byte|cp 0xFF|jp z, msc_actions"))

	If CU (&H01) Then v31W (v31T ("; IF a = b|cp 0x01|jr nz, msc_c01|call msc_read_vbyte|ld c, a|call msc_read_vbyte|cp c|jp nz, msc_skip_clause|jp msc_cond|.msc_c01"))
	If CU (&H02) Then v31W (v31T ("; IF a < b|cp 0x02|jr nz, msc_c02|call msc_read_vbyte|ld c, a|call msc_read_vbyte|ld b, a|ld a, c|cp b|jp nc, msc_skip_clause|jp msc_cond|.msc_c02"))
	If CU (&H03) Then v31W (v31T ("; IF a >= b|cp 0x03|jr nz, msc_c03|call msc_read_vbyte|ld c, a|call msc_read_vbyte|ld b, a|ld a, c|cp b|jp c, msc_skip_clause|jp msc_cond|.msc_c03"))
	If CU (&H04) Then v31W (v31T ("; IF a <> b|cp 0x04|jr nz, msc_c04|call msc_read_vbyte|ld c, a|call msc_read_vbyte|cp c|jp z, msc_skip_clause|jp msc_cond|.msc_c04"))
	If CU (&H05) Then v31W (v31T ("; IF NPANT = n|cp 0x05|jr nz, msc_c05|call msc_read_vbyte|ld c, a|ld a, (_n_pant)|cp c|jp nz, msc_skip_clause|jp msc_cond|.msc_c05"))
	If CU (&H21) Then v31W (v31T ("; IF PLAYER IN_X x1, x2 (pixels)|cp 0x21|jr nz, msc_c21|call msc_read_vbyte|ld c, a|ld a, (_p_px)|cp c|jp c, msc_skip_clause|call msc_read_vbyte|ld c, a|ld a, (_p_px)|ld b, a|ld a, c|cp b|jp c, msc_skip_clause|jp msc_cond|.msc_c21"))
	If CU (&H22) Then v31W (v31T ("; IF PLAYER IN_Y y1, y2 (pixels)|cp 0x22|jr nz, msc_c22|call msc_read_vbyte|ld c, a|ld a, (_p_py)|cp c|jp c, msc_skip_clause|call msc_read_vbyte|ld c, a|ld a, (_p_py)|ld b, a|ld a, c|cp b|jp c, msc_skip_clause|jp msc_cond|.msc_c22"))
	If CU (&H23) And vmk2 Then
		' MK2: the player is less than 16 pixels away from the tile, both ways
		v31W (v31T ("; IF PLAYER TOUCHES x, y (tiles): less than 16 pixels away, both ways|cp 0x23|jr nz, msc_c23|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld c, a|ld a, (_p_px)|sub c|add a, 15|cp 31|jp nc, msc_skip_clause|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld c, a|ld a, (_p_py)|sub c|add a, 15|cp 31|jp nc, msc_skip_clause|jp msc_cond|.msc_c23"))
	Else
		If CU (&H23) Then v31W (v31T ("; IF PLAYER TOUCHES x, y (tiles)|cp 0x23|jr nz, msc_c23|call msc_read_vbyte|ld c, a|ld a, (msc_tx)|cp c|jp nz, msc_skip_clause|call msc_read_vbyte|ld c, a|ld a, (msc_ty)|cp c|jp nz, msc_skip_clause|jp msc_cond|.msc_c23"))
	End If
	If CU (&H48) Then v31W (v31T ("; IF PLAYER HAS ITEM m|cp 0x48|jr nz, msc_c48|call msc_read_vbyte|ld c, a|call msc_find|jp nz, msc_skip_clause|jp msc_cond|.msc_c48"))
	If CU (&H49) Then v31W (v31T ("; IF PLAYER HASNT ITEM m|cp 0x49|jr nz, msc_c49|call msc_read_vbyte|ld c, a|call msc_find|jp z, msc_skip_clause|jp msc_cond|.msc_c49"))
	If CU (&H4A) Then v31W (v31T ("; IF SLOTS FREE: some slot is empty|cp 0x4A|jr nz, msc_c4A|ld c, MSC_EMPTY|call msc_find|jp nz, msc_skip_clause|jp msc_cond|.msc_c4A"))
	If CU (&H4B) Then v31W (v31T ("; IF NOT SLOTS FREE: no slot is empty|cp 0x4B|jr nz, msc_c4B|ld c, MSC_EMPTY|call msc_find|jp z, msc_skip_clause|jp msc_cond|.msc_c4B"))
	If vmk2 Then
		If CU (&H24) Then v31W (v31T ("; IF PLAYER FALLING: going down, not on the floor|cp 0x24|jr nz, msc_c24|ld a, (_possee)|or a|jp nz, msc_skip_clause|ld hl, (_p_vy)|bit 7, h|jp nz, msc_skip_clause|ld a, h|or l|jp z, msc_skip_clause|jp msc_cond|.msc_c24"))
		If CU (&H25) Then v31W (v31T ("; IF PLAYER NOT FALLING|cp 0x25|jr nz, msc_c25|ld a, (_possee)|or a|jp nz, msc_cond|ld hl, (_p_vy)|bit 7, h|jp nz, msc_cond|ld a, h|or l|jp nz, msc_skip_clause|jp msc_cond|.msc_c25"))
		If CU (&H26) Then v31W (v31T ("; IF PLAYER STILL|cp 0x26|jr nz, msc_c26|ld hl, (_p_vx)|ld a, h|or l|ld hl, (_p_vy)|or h|or l|jp nz, msc_skip_clause|jp msc_cond|.msc_c26"))
		If CU (&H40) Then v31W (v31T ("; IF ITEM t (PLAYER HAS ITEM t): some slot has it|cp 0x40|jr nz, msc_c40|call msc_read_vbyte|ld c, a|call msc_find|jp nz, msc_skip_clause|jp msc_cond|.msc_c40"))
		If CU (&H41) Then v31W (v31T ("; IF SEL_ITEM t: the selected slot has it|cp 0x41|jr nz, msc_c41|call msc_read_vbyte|ld c, a|call msc_sel|cp c|jp nz, msc_skip_clause|jp msc_cond|.msc_c41"))
	End If
	If CU (&HF0) Then v31W (v31T ("; IF TRUE|cp 0xF0|jp z, msc_cond"))
	v31W (v31T ("jp msc_cond"))
	v31W (v31T (".msc_skip_clause|ld hl, (msc_skip)|ld (msc_ptr), hl|jp msc_loop"))

	v31W (v31T (".msc_actions|call msc_read_byte|cp 0xFF|jp z, msc_loop"))
	If AU (&H00) Then v31W (v31T ("; SET x = v|cp 0x00|jr nz, msc_a00|call msc_read_i_v|ld (hl), a|jp msc_actions|.msc_a00"))
	If AU (&H01) Then v31W (v31T ("; INC x, v|cp 0x01|jr nz, msc_a01|call msc_read_i_v|add a, (hl)|ld (hl), a|jp msc_actions|.msc_a01"))
	If AU (&H02) Then v31W (v31T ("; DEC x, v|cp 0x02|jr nz, msc_a02|call msc_read_i_v|ld b, a|ld a, (hl)|sub b|ld (hl), a|jp msc_actions|.msc_a02"))
	If AU (&H20) Then v31W (v31T ("; SET TILE (x, y) = t|cp 0x20|jr nz, msc_a20|call msc_read_vbyte|ld (msc_x), a|call msc_read_vbyte|ld (_gpy), a|call msc_read_vbyte|ld (__t), a|ld a, (msc_x)|ld (_gpx), a|call _set_cell|jp msc_actions|.msc_a20"))
	If AU (&H21) Then v31W (v31T ("; SET BEH (x, y) = b|cp 0x21|jr nz, msc_a21|call msc_read_vbyte|ld (msc_x), a|call msc_read_vbyte|ld b, a|add a, a|add a, a|add a, a|add a, a|sub b|ld hl, msc_x|add a, (hl)|ld e, a|ld d, 0|push de|call msc_read_vbyte|pop de|ld hl, _map_attr|add hl, de|ld (hl), a|jp msc_actions|.msc_a21"))
	If AU (&H22) Then v31W (v31T ("; DECORATIONS: tile, y * 16 + x... 0xFF, painted by the engine (as the map ones)|cp 0x22|jr nz, msc_a22|ld hl, (msc_ptr)|ld (_decos_ptr), hl|call _draw_decorations|ld hl, (_decos_ptr)|ld (msc_ptr), hl|jp msc_actions|.msc_a22"))
	If AU (&H68) Then v31W (v31T ("; SET SLOT n = m|cp 0x68|jr nz, msc_a68|call msc_read_vbyte|push af|call msc_read_vbyte|pop de|ld e, d|ld d, 0|ld hl, _item|add hl, de|ld (hl), a|jp msc_actions|.msc_a68"))
	If AU (&H69) Then v31W (v31T ("; ADD ITEM m: in the first empty slot (if there is one)|cp 0x69|jr nz, msc_a69|call msc_read_vbyte|ld e, a|ld c, MSC_EMPTY|call msc_find|jp nz, msc_actions|ld (hl), e|jp msc_actions|.msc_a69"))
	If AU (&H6A) Then v31W (v31T ("; REMOVE ITEM m: the first slot with it|cp 0x6A|jr nz, msc_a6A|call msc_read_vbyte|ld c, a|call msc_find|jp nz, msc_actions|ld (hl), MSC_EMPTY|jp msc_actions|.msc_a6A"))
	If AU (&H6D) And vmk2 Then
		' MK2: the screen is drawn again even if it is the same one; the player
		' stops; the clause ends
		v31W (v31T ("; WARP TO n, x, y: the screen drawn again, the player stopped; the clause ends|cp 0x6D|jr nz, msc_a6D|call msc_read_vbyte|ld (_n_pant), a|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld (_p_px), a|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld (_p_py), a|ld a, 0xFF|ld (_o_pant), a|ld hl, 0|ld (_p_vx), hl|ld (_p_vy), hl|jp msc_skip_clause|.msc_a6D"))
	Else
		If AU (&H6D) Then v31W (v31T ("; WARP TO n, x, y (the engine draws screen n)|cp 0x6D|jr nz, msc_a6D|call msc_read_vbyte|ld (_n_pant), a|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld (_p_px), a|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld (_p_py), a|jp msc_actions|.msc_a6D"))
	End If
	' (MK1 v4.x: play_sfx is __FASTCALL__, n in L)
	If AU (&HE0) Then v31W (v31T ("; SOUND n|cp 0xE0|jr nz, msc_aE0|call msc_read_vbyte|" & IIf (v4x, "ld l, a", "ld (_gpt), a") & "|call _play_sfx|jp msc_actions|.msc_aE0"))
	If AU (&H14) Then v31W (v31T ("; SWAP a, b|cp 0x14|jr nz, msc_a14|call msc_read_vbyte|call msc_lvalue|push hl|call msc_read_vbyte|call msc_lvalue|pop de|ld a, (de)|ld b, (hl)|ld (hl), a|ld a, b|ld (de), a|jp msc_actions|.msc_a14"))
	If AU (&HE1) And v4x Then
		' (the engine shows the sprites, whatever the machine)
		v31W (v31T ("; SHOW|cp 0xE1|jr nz, msc_aE1|call _show_now|jp msc_actions|.msc_aE1"))
	ElseIf AU (&HE1) Then
		v31W (v31T ("; SHOW|cp 0xE1|jr nz, msc_aE1|call SPUpdateNow|jp msc_actions|.msc_aE1"))
	End If
	If AU (&HE2) Then v31W (v31T ("; RECHARGE: all the life back|cp 0xE2|jr nz, msc_aE2|ld a, PLAYER_LIFE|ld (_p_life), a|jp msc_actions|.msc_aE2"))
	If AU (&HE6) Then v31W (v31T ("; TEXT BOX: the text at LSB MSB of the texts|cp 0xE6|jr nz, msc_aE6|call msc_read_byte|ld e, a|call msc_read_byte|ld d, a|ex de, hl|call _run_text_box|jp msc_actions|.msc_aE6"))
	If AU (&HE3) And mk2Rampage Then
		v31W (v31T ("; TEXT: length, the characters, 0 (copied to msc_str), at TEXT_X, TEXT_Y in TEXT_A|cp 0xE3|jr nz, msc_aE3|call msc_read_byte|ld b, a|ld de, msc_str|.msc_aE3_copy|push bc|push de|call msc_read_byte|pop de|pop bc|ld (de), a|inc de|djnz msc_aE3_copy|ld hl, msc_str|ld (_gp_gen), hl|ld a, TEXT_X|ld (__x), a|ld a, TEXT_Y|ld (__y), a|ld a, TEXT_A|ld (__c), a|call _print_str|jp msc_actions|.msc_aE3"))
	ElseIf AU (&HE3) Then
		v31W (v31T ("; TEXT: length, the characters, 0, at TEXT_X, TEXT_Y in TEXT_A|cp 0xE3|jr nz, msc_aE3|call msc_read_byte|ld (_gp_gen), hl|ld c, a|ld b, 0|add hl, bc|ld (msc_ptr), hl|ld a, TEXT_X|ld (__x), a|ld a, TEXT_Y|ld (__y), a|ld a, TEXT_A|ld (__c), a|call _print_str|jp msc_actions|.msc_aE3"))
	End If
	If AU (&HE5) And vmk2 Then
		v31W (v31T ("; PAUSE n (frames of 1/50 s, or a key)|cp 0xE5|jr nz, msc_aE5|call msc_read_vbyte|ld l, a|ld h, 0|call _espera_activa|jp msc_actions|.msc_aE5"))
	Else
		If AU (&HE5) Then v31W (v31T ("; PAUSE n (frames of 1/50 s)|cp 0xE5|jr nz, msc_aE5|call msc_read_vbyte|or a|jp z, msc_actions|ld b, a|.msc_aE5_loop|halt|djnz msc_aE5_loop|jp msc_actions|.msc_aE5"))
	End If
	If AU (&H74) Then v31W (v31T ("; SET FIRE ZONE x1, y1, x2, y2 (pixels; all 0: none)|cp 0x74|jr nz, msc_a74|call msc_read_vbyte|ld (_f_zone), a|call msc_read_vbyte|ld (_f_zone + 1), a|call msc_read_vbyte|ld (_f_zone + 2), a|call msc_read_vbyte|ld (_f_zone + 3), a|ld hl, _f_zone|ld a, (hl)|inc hl|or (hl)|inc hl|or (hl)|inc hl|or (hl)|ld (_f_zone_ac), a|jp msc_actions|.msc_a74"))
	If AU (&HE4) And v45 Then v31W (v31T ("; EXTERN n: do_extern_action, with n in gpt|cp 0xE4|jr nz, msc_aE4|call msc_read_vbyte|ld (_gpt), a|call _do_extern_action|jp msc_actions|.msc_aE4"))
	If AU (&HE8) And vmk2 Then v31W (v31T ("; EXTERN_E n, m: do_extern_action, with n in gpt and m in gpd|cp 0xE8|jr nz, msc_aE8|call msc_read_vbyte|ld (_gpt), a|call msc_read_vbyte|ld (_gpd), a|call _do_extern_action|jp msc_actions|.msc_aE8"))
	If AU (&H7D) And v45 Then v31W (v31T ("; REDRAW: the screen again, from the map (no ENTERING)|cp 0x7D|jr nz, msc_a7D|call _redraw_scr|jp msc_actions|.msc_a7D"))
	If AU (&H80) And vmk2 Then
		' MK2: killed enemies stay dead; the clause ends
		v31W (v31T ("; REENTER: the screen again, and its ENTERING sections; the clause ends|cp 0x80|jr nz, msc_a80|xor a|ld (_do_respawn), a|dec a|ld (_o_pant), a|jp msc_skip_clause|.msc_a80"))
	Else
		If AU (&H80) Then v31W (v31T ("; REENTER: the screen again, and its ENTERING sections (the engine)|cp 0x80|jr nz, msc_a80|ld a, 0xFF|ld (_scr_drawn), a|jp msc_actions|.msc_a80"))
	End If
	If AU (&H81) And vmk2 Then
		v31W (v31T ("; FLICKER: the player cannot be hurt a while|cp 0x81|jr nz, msc_a81|ld a, 2|ld (_p_state), a|ld a, 50|ld (_p_state_ct), a|jp msc_actions|.msc_a81"))
	Else
		If AU (&H81) Then v31W (v31T ("; FLICKER: the player cannot be hurt a while|cp 0x81|jr nz, msc_a81|ld a, PLAYER_FLICKER_TIME|ld (_p_flicker), a|jp msc_actions|.msc_a81"))
	End If
	If AU (&H83) Then v31W (v31T ("; OVERRIDE COLLISION: the enemy does not hurt the player (ON ENEMY HIT)|cp 0x83|jr nz, msc_a83|ld a, 1|ld (_en_no_touch), a|jp msc_actions|.msc_a83"))
	If AU (&H82) Then v31W (v31T ("; FLIPFLOP f: f = 1 - f|cp 0x82|jr nz, msc_a82|call msc_read_vbyte|call msc_lvalue|ld a, 1|sub (hl)|ld (hl), a|jp msc_actions|.msc_a82"))
	If vmk2 Then
		If AU (&H75) Then v31W (v31T ("; SET ITEM t: in the first empty slot (none: nothing)|cp 0x75|jr nz, msc_a75|call msc_read_vbyte|ld e, a|ld c, 0|call msc_find|jp nz, msc_actions|ld (hl), e|call _display_items|jp msc_actions|.msc_a75"))
		If AU (&H76) Then v31W (v31T ("; REMOVE ITEM t: the first slot with it, empty|cp 0x76|jr nz, msc_a76|call msc_read_vbyte|ld c, a|call msc_find|jp nz, msc_actions|ld (hl), 0|call _display_items|jp msc_actions|.msc_a76"))
		If AU (&H77) Then v31W (v31T ("; SET ITEM s = t|cp 0x77|jr nz, msc_a77|call msc_read_vbyte|push af|call msc_read_vbyte|pop de|ld e, d|ld d, 0|ld hl, _items|add hl, de|ld (hl), a|call _display_items|jp msc_actions|.msc_a77"))
		If AU (&H78) Then v31W (v31T ("; ADD CONTAINER f, x, y: a floating object showing the tile in flag f|cp 0x78|jr nz, msc_a78|call msc_read_vbyte|or 0x80|jr msc_fo_add|.msc_a78"))
		If AU (&H84) Then v31W (v31T ("; ADD FLOATING OBJECT t, x, y|cp 0x84|jr nz, msc_a84|call msc_read_vbyte|.msc_fo_add|ld (_fo_new_t), a|call msc_read_vbyte|ld (_fo_new_x), a|call msc_read_vbyte|ld (_fo_new_y), a|call _fo_add|jp msc_actions|.msc_a84"))
		If AU (&H78) And Not AU (&H84) Then v31W (v31T ("jp msc_actions|.msc_fo_add|ld (_fo_new_t), a|call msc_read_vbyte|ld (_fo_new_x), a|call msc_read_vbyte|ld (_fo_new_y), a|call _fo_add|jp msc_actions"))
		If AU (&H85) Then v31W (v31T ("; SETX x: the player to column x (tiles)|cp 0x85|jr nz, msc_a85|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld (_p_px), a|jp msc_actions|.msc_a85"))
		If AU (&H86) Then v31W (v31T ("; SETY y: the player to row y (tiles)|cp 0x86|jr nz, msc_a86|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld (_p_py), a|jp msc_actions|.msc_a86"))
		If AU (&H71) Then v31W (v31T ("; SET TIMER v, lapse|cp 0x71|jr nz, msc_a71|call msc_read_vbyte|ld (_timer_t), a|call msc_read_vbyte|ld (_timer_frames), a|xor a|ld (_timer_count), a|ld (_timer_zero), a|jp msc_actions|.msc_a71"))
		If AU (&H72) Then v31W (v31T ("; TIMER START|cp 0x72|jr nz, msc_a72|ld a, 1|ld (_timer_on), a|jp msc_actions|.msc_a72"))
		If AU (&H73) Then v31W (v31T ("; TIMER STOP|cp 0x73|jr nz, msc_a73|xor a|ld (_timer_on), a|jp msc_actions|.msc_a73"))
	End If
	If AU (&HF0) Then v31W (v31T ("; WIN GAME|cp 0xF0|jr nz, msc_aF0|ld a, 1|ld (_script_result), a|ret|.msc_aF0"))
	If AU (&HF1) Then v31W (v31T ("; GAME OVER|cp 0xF1|jr nz, msc_aF1|ld a, 2|ld (_script_result), a|ret|.msc_aF1"))
	If AU (&HF2) Then v31W (v31T ("; BREAK|cp 0xF2|ret z"))
	v31W (v31T ("jp msc_actions"))

	If mk2Rampage Then
		v31W (v31T ("; A byte of the script, in A (HL: what follows it): from RAM page SCRIPT_PAGE|.msc_read_byte|ld hl, (msc_ptr)|call msc_paged_read|inc hl|ld (msc_ptr), hl|ret"))
	Else
		v31W (v31T ("; A byte of the script, in A (HL: what follows it)|.msc_read_byte|ld hl, (msc_ptr)|ld a, (hl)|inc hl|ld (msc_ptr), hl|ret"))
	End If
	v31W (v31T ("; A value: a number, or 0xFF and the flag (or special variable) with it|.msc_read_vbyte|call msc_read_byte|cp 0xFF|ret nz|call msc_read_vbyte"))
	v31RV 254, "_n_pant", "NPANT"
	v31RV 253, "_p_px", "PX"
	v31RV 252, "_p_py", "PY"
	v31RV 251, "_p_killed", "KILLED"
	v31RV 250, "_p_objs", "OBJS"
	v31RV 249, "_p_life", "LIFE"
	v31RV 248, "msc_tx", "TX"
	v31RV 247, "msc_ty", "TY"
	v31RV 246, "msc_tn", "TN"
	v31RV 245, "_hotspot_t", "HOTSPOT"
	v31RV 238, "__en_t", "EN_T"
	v31RV 237, "_gpit", "EN_N"
	v31RV 236, "__en_x", "EN_X"
	v31RV 235, "__en_y", "EN_Y"
	v31RV 234, "_o_pant", "OPANT"
	If vmk2 Then
		v31RV 228, "_timer_t", "TIMER"
		v31RV 227, "_items_sel", "SLOT_SELECTED"
		If RV (226) Then v31W (v31T ("cp 226" & Chr (9) & Chr (9) & "; ITEM_SELECTED|jr nz, msc_rv_226|jp msc_sel|.msc_rv_226"))
	End If
	If v45 And Not vmk2 Then
		If RV (223) Then v31W (v31T ("cp 223" & Chr (9) & Chr (9) & "; P_INI_X|jr nz, msc_rv_223|ld a, PLAYER_INI_X * 16|ret|.msc_rv_223"))
		If RV (222) Then v31W (v31T ("cp 222" & Chr (9) & Chr (9) & "; P_INI_Y|jr nz, msc_rv_222|ld a, PLAYER_INI_Y * 16|ret|.msc_rv_222"))
		v31RV 221, "_sc_show_coins", "SHOW_COINS"
		v31RV 220, "_sc_kill_slowly", "KILL_SLOWLY"
		v31RV 219, "_sc_fanties_move", "FANTIES_MOVE"
		v31RV 218, "_sc_make_fanties", "MAKE_FANTIES"
	End If
	' TILE AT (x, y), BEH AT (x, y): the map of the screen (BC is kept)
	If RV (&HE8) Then v31W (v31T ("cp 0xE8" & Chr (9) & Chr (9) & "; TILE AT (x, y)|jr nz, msc_rv_232|ld hl, _map_buff|jr msc_at|.msc_rv_232"))
	If RV (&HE7) Then v31W (v31T ("cp 0xE7" & Chr (9) & Chr (9) & "; BEH AT (x, y)|jr nz, msc_rv_231|ld hl, _map_attr|jr msc_at|.msc_rv_231"))
	v31W (v31T ("ld e, a|ld d, 0|ld hl, _flags|add hl, de|ld a, (hl)|ret"))
	If RV (&HE8) Or RV (&HE7) Then
		v31W (v31T (".msc_at|push bc|push hl|call msc_read_vbyte|push af|call msc_read_vbyte|ld b, a|add a, a|add a, a|add a, a|add a, a|sub b|pop bc|add a, b|ld e, a|ld d, 0|pop hl|add hl, de|ld a, (hl)|pop bc|ret"))
	End If

	v31W (v31T ("; What to change (HL) and the value (A)|.msc_read_i_v|call msc_read_vbyte|push af|call msc_read_vbyte|ld (msc_x), a|pop af|call msc_lvalue|ld a, (msc_x)|ret"))
	v31W (v31T (".msc_lvalue"))
	v31LV 254, "_n_pant", "NPANT"
	v31LV 253, "_p_px", "PX"
	v31LV 252, "_p_py", "PY"
	v31LV 251, "_p_killed", "KILLED"
	v31LV 250, "_p_objs", "OBJS"
	v31LV 249, "_p_life", "LIFE"
	v31LV 238, "__en_t", "EN_T"
	v31LV 236, "__en_x", "EN_X"
	v31LV 235, "__en_y", "EN_Y"
	v31LV 234, "_o_pant", "OPANT"
	If vmk2 Then
		v31LV 228, "_timer_t", "TIMER"
		v31LV 227, "_items_sel", "SLOT_SELECTED"
	End If
	If v45 And Not vmk2 Then
		v31LV 248, "msc_tx", "TX"
		v31LV 247, "msc_ty", "TY"
		v31LV 221, "_sc_show_coins", "SHOW_COINS"
		v31LV 220, "_sc_kill_slowly", "KILL_SLOWLY"
		v31LV 219, "_sc_fanties_move", "FANTIES_MOVE"
		v31LV 218, "_sc_make_fanties", "MAKE_FANTIES"
	End If
	v31W (v31T ("ld e, a|ld d, 0|ld hl, _flags|add hl, de|ret"))

	If vmk2 Then
		If CU (&H40) Or AU (&H75) Or AU (&H76) Then
			v31W (v31T ("; The first slot of items [] with C: Z, and HL points at it (NZ if none)|.msc_find|ld hl, _items|ld b, ITEMSET_SIZE|.msc_find_loop|ld a, (hl)|cp c|ret z|inc hl|djnz msc_find_loop|ret"))
		End If
		If CU (&H41) Or RV (226) Then
			v31W (v31T ("; The item in the selected slot, in A|.msc_sel|ld a, (_items_sel)|ld e, a|ld d, 0|ld hl, _items|add hl, de|ld a, (hl)|ret"))
		End If
	ElseIf CU (&H48) Or CU (&H49) Or CU (&H4A) Or CU (&H4B) Or AU (&H69) Or AU (&H6A) Then
		v31W (v31T ("; The first slot of item [] with C: Z, and HL points at it (NZ if none)|.msc_find|ld hl, _item|ld b, MAX_ITEMS|.msc_find_loop|ld a, (hl)|cp c|ret z|inc hl|djnz msc_find_loop|ret"))
	End If

	v31W ("#endasm")
	v31W ("}")
	Close #v31Out
	Print "Wrote the script (" & mainBinIdx & " bytes) and its interpreter to " & fName
End Sub

' grammar=file: the language of the mode, as JSON, for editors (the
' Churrera's script editor). Only v=3.1 for now.
Sub writeGrammar (fName As String)
	Dim As Integer f = FreeFile
	Open fName For Output As #f
		Print #f, "{"
		Print #f, "	" & Chr (34) & "msc" & Chr (34) & ": " & Chr (34) & "4.8.20261111" & Chr (34) & ", " & Chr (34) & "mode" & Chr (34) & ": " & Chr (34) & IIf (vmk2, "mk2v1", IIf (v46, "4.6", IIf (v45, "4.5", IIf (v4x, "4.X", "3.1")))) & Chr (34) & ","
		Print #f, "	" & Chr (34) & "comment" & Chr (34) & ": " & Chr (34) & "#" & Chr (34) & ", " & Chr (34) & "keywords" & Chr (34) & ": [" & Chr (34) & "IF" & Chr (34) & ", " & Chr (34) & "THEN" & Chr (34) & ", " & Chr (34) & "END" & Chr (34) & "],"
		Print #f, "	" & Chr (34) & "values" & Chr (34) & ": " & Chr (34) & "a number, FLAG n (or $n), %ALIAS (a flag, numbered from 0 in the order the aliases appear), a variable, or an expression" & Chr (34) & ","
		Print #f, "	" & Chr (34) & "sections" & Chr (34) & ": ["
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "ENTERING GAME" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Once, when a game starts, before the first screen." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "ENTERING ANY" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Every time a screen is entered, before ENTERING SCREEN n." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "ENTERING SCREEN n" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "When screen n is entered." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "PRESS_FIRE AT ANY" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & IIf (vmk2, "The action key, or the player in the fire zone (or a floating object that falls, ENABLE_FO_SCRIPTING); before PRESS_FIRE AT SCREEN n.", IIf (v45, "The action key, getting onto a tile with behaviour 128, or into the fire zone; before PRESS_FIRE AT SCREEN n.", "The action key, getting onto a tile with behaviour 128, or an enemy killed; before PRESS_FIRE AT SCREEN n.")) & Chr (34) & " },"
		If vmk2 Then
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "PLAYER KILLS ENEMY" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Every enemy killed (RUN_SCRIPT_ON_KILL)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "ON TIMER OFF" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The timer reaches 0 (TIMER_SCRIPT_0)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "END OF LEVEL" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "With levels: the scripts of a level end here, and the next level's start." & Chr (34) & " },"
		End If
		If v45 And Not vmk2 Then
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "PLAYER GETS COIN" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Every coin the player takes (ENABLE_COINS)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "PLAYER KILLS ENEMY" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Every enemy killed (stepped on, shot, or under a box): EN_T, EN_N, EN_X, EN_Y say which." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "ON ENEMY HIT" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "An enemy hurts the player (every frame it does): EN_T, EN_N, EN_X, EN_Y say which. OVERRIDE COLLISION there and it doesn't." & Chr (34) & " },"
		End If
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "PRESS_FIRE AT SCREEN n" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The same, in screen n." & Chr (34) & " }"
		Print #f, "	],"
		Print #f, "	" & Chr (34) & "conditions" & Chr (34) & ": ["
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF FLAG f = v" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Flag f (or a variable) is v." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF FLAG f <> v" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Flag f is not v." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF FLAG f < v" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Flag f is less than v." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF FLAG f > v" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Flag f is more than v." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF FLAG f <= v" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Flag f is v or less." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF FLAG f >= v" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Flag f is v or more." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF NPANT = n" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The player is in screen n." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF PLAYER TOUCHES x, y" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The middle of the player is on tile (x, y)." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF PLAYER IN_X x1, x2" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The player (his top left pixel) is between x1 and x2, both included." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF PLAYER IN_Y y1, y2" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The player (his top left pixel) is between y1 and y2, both included." & Chr (34) & " },"
		If vmk2 Then
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF PLAYER FALLING" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Side view: the player is going down (not on the floor)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF PLAYER NOT FALLING" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The player is on the floor." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF PLAYER STILL" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The player is not moving." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF PLAYER HAS ITEM t" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Some slot of the item set has item t (ENABLE_ITEMSET)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF SEL_ITEM t" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The selected slot has item t." & Chr (34) & " },"
		End If
		If Not v4x Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF PLAYER HAS ITEM m" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Some slot has item m." & Chr (34) & " },"
		If Not v4x Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF PLAYER HASNT ITEM m" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "No slot has item m." & Chr (34) & " },"
		If Not v4x Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF SLOTS FREE" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Some slot is empty (an item can be added)." & Chr (34) & " },"
		If Not v4x Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF NOT SLOTS FREE" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "No slot is empty." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "IF TRUE" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Always." & Chr (34) & " }"
		Print #f, "	],"
		Print #f, "	" & Chr (34) & "commands" & Chr (34) & ": ["
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SET FLAG f = v" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Flag f (or a variable that can be changed) takes the value v." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "INC FLAG f, v" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Adds v to flag f (or a variable)." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "DEC FLAG f, v" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Takes v from flag f (or a variable)." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SET TILE (x, y) = t" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Tile t at (x, y), with its behaviour, until the screen is entered again." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SET BEH (x, y) = b" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Behaviour b at (x, y)." & Chr (34) & " },"
		If Not v4x Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "ADD ITEM m" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Item m in the first empty slot (if there is one)." & Chr (34) & " },"
		If Not v4x Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "REMOVE ITEM m" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Empties the first slot with item m." & Chr (34) & " },"
		If Not v4x Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SET SLOT n = m" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Slot n gets item m." & Chr (34) & " },"
		If v4x Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SWAP a, b" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Flags a and b (or variables) swap their values." & Chr (34) & " },"
		If v4x Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "RECHARGE" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "All the life back (PLAYER_LIFE)." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "DECORATIONS" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Many tiles at once: then one line x, y, t for each, and END." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "WARP TO n, x, y" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The player goes to screen n, tile (x, y)." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "TEXT \" & Chr (34) & "...\" & Chr (34) & "" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & IIf (vmk2, "Prints the text at TEXT_X, TEXT_Y, in TEXT_A. A | starts a new line.", "Prints the text at TEXT_X, TEXT_Y. A | starts a new line.") & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SOUND n" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Plays sound effect n." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SHOW" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Puts the sprites on the screen now." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "PAUSE n" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Waits n fiftieths of a second." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "WIN GAME" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The game is won." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "GAME OVER" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The game is lost." & Chr (34) & " },"
		If v46 Then
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "TEXT BOX \" & Chr (34) & "...\" & Chr (34) & "" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & IIf (vmk2, "Shows the text in a box (text_box_show, dev/my/text_box.h), and waits for fire. Packed in 5 bits a character.", "Shows the text in the text box (TEXT_BOX_WIDTH, TEXT_BOX_Y), and waits for fire. Packed in 5 bits a character and wrapped by itself.") & Chr (34) & " },"
		End If
		If vmk2 Then
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SET ITEM t" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Item t in the first empty slot of the item set (nothing if there is none)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SET ITEM s = t" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Slot s (0 to ITEMSET_SIZE - 1) gets item t." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "REMOVE ITEM t" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Empties the first slot with item t." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "ADD FLOATING OBJECT t, x, y" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Tile t floats at tile (x, y) of the screen (ENABLE_FLOATING_OBJECTS): a box, an item..." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "ADD CONTAINER f, x, y" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "A container at tile (x, y): flag f holds its item (ENABLE_FO_OBJECT_CONTAINERS)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SET TIMER v, l" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The timer at v, and l frames between decrements (TIMER_ENABLE)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "TIMER START" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The timer runs." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "TIMER STOP" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The timer stops." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SETX x" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The player to column x (tiles)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SETY y" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The player to row y (tiles)." & Chr (34) & " },"
		End If
		If v45 Then
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SET_FIRE_ZONE x1, y1, x2, y2" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The fire zone, in pixels: the player in it runs the PRESS_FIRE sections. Off on entering a screen, or with 0, 0, 0, 0." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SET_FIRE_ZONE_TILES x1, y1, x2, y2" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The same, in tiles (both included; numbers only)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "REDRAW" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The screen again, from the map, without running ENTERING." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "REENTER" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The screen again, and its ENTERING sections. The player stays where he is." & Chr (34) & " },"
			If Not vmk2 Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "NEXT_LEVEL" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The next screen, and the player at the start: INC NPANT, 1; SET PX = P_INI_X; SET PY = P_INI_Y." & Chr (34) & " },"
			If Not vmk2 Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "OVERRIDE COLLISION" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "In ON ENEMY HIT: the enemy does not hurt the player this time (nor pushes him)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "FLICKER" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & IIf (vmk2, "The player flickers: he can not be hurt for a while.", "The player flickers: he can not be hurt for a while (PLAYER_FLICKER_TIME).") & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "FLIPFLOP f" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Flag f becomes 1 - f (0 and 1 swap)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "EXTERN n" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Runs the game code, do_extern_action, with n in gpt (dev/my/extern.h)." & Chr (34) & " },"
			If vmk2 Then Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "EXTERN_E n, m" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Runs the game code, do_extern_action, with n in gpt and m in gpd (dev/my/extern.h)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "ADD FLAGS a, b" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Adds flag b to flag a (INC FLAG a, FLAG b)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "SUB FLAGS a, b" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Takes flag b from flag a (DEC FLAG a, FLAG b)." & Chr (34) & " },"
		End If
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "BREAK" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Ends the section here." & Chr (34) & " }"
		Print #f, "	],"
		Print #f, "	" & Chr (34) & "expressions" & Chr (34) & ": ["
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "TILE AT (x, y)" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The tile at (x, y) of the screen." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "syntax" & Chr (34) & ": " & Chr (34) & "BEH AT (x, y)" & Chr (34) & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The behaviour at (x, y) of the screen." & Chr (34) & " }"
		Print #f, "	],"
		Print #f, "	" & Chr (34) & "blocks" & Chr (34) & ": ["
		Print #f, "		{ " & Chr (34) & "start" & Chr (34) & ": [" & Chr (34) & "DECORATIONS" & Chr (34) & ", " & Chr (34) & "DECOS" & Chr (34) & "], " & Chr (34) & "line" & Chr (34) & ": " & Chr (34) & "x, y, t" & Chr (34) & ", " & Chr (34) & "end" & Chr (34) & ": [" & Chr (34) & "END" & Chr (34) & ", " & Chr (34) & "END DECORATIONS" & Chr (34) & "], " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "A tile t at (x, y): x 0-14, y 0-9." & Chr (34) & " }"
		Print #f, "	],"
		Print #f, "	" & Chr (34) & "variables" & Chr (34) & ": ["
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "NPANT" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 254, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The screen." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "OPANT" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 234, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The screen the player came from." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "PX" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 253, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The x of the player, in pixels." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "PY" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 252, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The y of the player, in pixels." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "TX" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 248, " & Chr (34) & "writable" & Chr (34) & ": " & IIf (v45 And Not vmk2, "true", "false") & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The tile column under the middle of the player." & IIf (v45 And Not vmk2, " Writing it puts the player in that column.", "") & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "TY" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 247, " & Chr (34) & "writable" & Chr (34) & ": " & IIf (v45 And Not vmk2, "true", "false") & ", " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The tile row under the middle of the player." & IIf (v45 And Not vmk2, " Writing it puts the player in that row.", "") & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "TN" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 246, " & Chr (34) & "writable" & Chr (34) & ": false, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The tile under the middle of the player." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "LIFE" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 249, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Life." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "OBJS" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 250, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Objects taken." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "KILLED" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 251, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Enemies killed." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "HOTSPOT" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 245, " & Chr (34) & "writable" & Chr (34) & ": false, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The type of the hotspot of the screen." & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "EN_T" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 238, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & IIf (vmk2, "The enemy killed (PLAYER KILLS ENEMY): its type byte.", IIf (v45, "The enemy (killed, or hitting the player): its type (+ 16: dead).", "Killed enemy: its type (+ 16: dead).")) & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "EN_X" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 236, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & IIf (vmk2, "The enemy killed: its x.", IIf (v45, "The enemy (killed, or hitting the player): its x.", "Killed enemy: its x.")) & Chr (34) & " },"
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "EN_Y" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 235, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & IIf (vmk2, "The enemy killed: its y.", IIf (v45, "The enemy (killed, or hitting the player): its y.", "Killed enemy: its y.")) & Chr (34) & " },"
		If v45 And Not vmk2 Then
			Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "P_INI_X" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 223, " & Chr (34) & "writable" & Chr (34) & ": false, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Where the player starts: x, in pixels (PLAYER_INI_X * 16)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "P_INI_Y" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 222, " & Chr (34) & "writable" & Chr (34) & ": false, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Where the player starts: y, in pixels (PLAYER_INI_Y * 16)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "SHOW_COINS" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 221, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "1: coins are shown; 0: drawn as COIN_TILE_DEACT_SUBS (COINS_DEACTIVABLE). 0 at the start." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "KILL_SLOWLY" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 220, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "1: evil zones (behaviour 3) kill slowly, with a gauge; 0: at once. 0 at the start." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "FANTIES_MOVE" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 219, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "0: the fanties stay still (they still hurt). 1 at the start." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "MAKE_FANTIES" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 218, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "1: on entering a screen, its empty enemy places become fanties. 0 at the start." & Chr (34) & " },"
		End If
		If vmk2 Then
			Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "TIMER" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 228, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The timer (TIMER_ENABLE)." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "SLOT_SELECTED" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 227, " & Chr (34) & "writable" & Chr (34) & ": true, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The selected slot of the item set." & Chr (34) & " },"
			Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "ITEM_SELECTED" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 226, " & Chr (34) & "writable" & Chr (34) & ": false, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "The item in the selected slot." & Chr (34) & " },"
		End If
		Print #f, "		{ " & Chr (34) & "name" & Chr (34) & ": " & Chr (34) & "EN_N" & Chr (34) & ", " & Chr (34) & "flag" & Chr (34) & ": 237, " & Chr (34) & "writable" & Chr (34) & ": false, " & Chr (34) & "help" & Chr (34) & ": " & Chr (34) & "Killed enemy: its number in the screen (0-2)." & Chr (34) & " }"
		Print #f, "	]"
		Print #f, "}"
	Close #f
End Sub

#include "msc4c64.bas"			' target=c64: the Commodore 64's interpreter
#include "msc4gb.bas"			' target=gb: the Game Boy's interpreter
#include "msc4zx81.bas"			' target=zx81: the ZX81's interpreter
#include "msc4v32.bas"			' v=3 grammar=: MK1 v3.2's language

Sub usage
	Print "usage:"
	Print ""
	Print "msc4.exe in=f1.spt[,f2.spt,...] v=3|3.1|4.X|4.5|4.6|4|5 target=cpc|zx|gb|c64|zx81 rooms=N [text=text.bin] [texts=texts.h] [textwidth=N]"
	Print "         [interpreter=msci.asm] [noindexed] [fastnpant] [jumptable]"
	Print "         in is [a list of|the] input filename."
	Print "           msc4 will generate a f.bin per input,"
	Print "           but only one common interpreter."
	Print "         v is the MK1 base version, 3, 4, or 5; 3.1 (or 3_1) is MK1 v3.1,"
	Print "           a subset of the language with its own items; 4.X (or 4_X) is"
	Print "           MK1 v4.x (4.0): v3.1's without its items, plus SWAP, RECHARGE;"
	Print "           4.5 is v4.x's plus MK1 v4.5's sections, variables and commands"
	Print "         target: is the target OM (zx or cpc; with v=3, gb: RGBDS assembly, c64: ca65 assembly, zx81: msc.h for MK1_81)"
	Print "         rooms: is the total of rooms in the map"
	Print "         interpreter: for custom interpreter filename"
	Print "         noindexed: if you are only using general sections (ANY, etc)"
	Print "         fastnpant: generates a (faster) special opcode for IF NPANT"
	Print "         jumptable: code based jump table rather than index"
	Print ""
	Print "msc4.exe in=f1.spt[,f2.spt,...] v=3_100 output=c [rooms=N]"
	Print "         [interpreter=msc-config.h] [scripts=msc-scripts.h] [text=text.bin] [textres]"
	Print "         [textwidth=N]"
	Print "         MK1 v3.100: the interpreter is the engine's src/dev/msc.h, in C. msc4"
	Print "         writes f.spt.bin per input, msc-config.h (what the interpreter needs)"
	Print "         and msc-scripts.h (the bytecode and the texts, as C arrays)."
	Print "         textres: the texts only go to text= (a 128K resource)."
	Print "         textwidth: lines of N characters, whatever TEXT WIDTH says (for"
	Print "         example, narrower for the Game Boy)."
	Print ""
	Print "msc4.exe in=script.spt v=5.X rooms=N [rampage]"
	Print "         MTE MK1 v5 (La Churrera): msc3_mk1's language; writes scripts.bin,"
	Print "         msc-config.h and msc.h (the interpreter, in assembly)."
	Print "         rampage: the scripts are read from RAM page SCRIPT_PAGE (128K)"
	Print ""
	Print "msc4.exe in=script.spt v=mk2v1 target=zx|cpc rooms=N [rampage] [text=...]"
	Print "         MK2 v1; rampage: the bytecode (script.spt.bin) goes to RAM page"
	Print "         SCRIPT_PAGE at 0xC000 (the ZX 128K): the engine reads it with"
	Print "         msc_paged_read (A = the byte at HL, in that page)"
	Print ""
	Print "msc4.exe v=3.1 grammar=lang.json"
	Print "         writes the language of the mode (sections, conditions, commands,"
	Print "         variables) as JSON, for editors: v=3.1, 4.X, 4.5 and 5.X,"
	Print "         and v=3 target=zx81."
End Sub

'' Interfaz
'' in=f1,f2,f3 ... genera f1.bin, f2.bin... pero el mismo intérprete
'' v=3|4|5
'' target=cpc|zx


Dim As String mandatory (2) = { "in", "v", "target" }
Dim As Integer fIn, fOut, i
Dim As String fileIns(127)
Dim As String fileText
Dim As Integer isEntering, room

Print "msc v4.16.20261230 ~ ";

sclpParseAttrs

' v=5.X: MTE MK1 v5's scripts (msc3_mk1's language and bytecode), with an
' interpreter in assembly: msc4v5.bas
Select Case LCase (sclpGetValue ("v"))
	Case "5.x", "5_x", "5x"
		Print "(MTE MK1 v5) "
		If sclpGetValue ("grammar") <> "" Then
			MSC5.writeGrammar5 sclpGetValue ("grammar")
			Print "wrote the grammar of MTE MK1 v5 to " & sclpGetValue ("grammar")
			End 0
		End If
		End MSC5.compile (sclpGetValue ("in"), Val (sclpGetValue ("rooms")), sclpGetValue ("rampage") <> "")
End Select

' grammar=file (with v): the language, for editors; nothing is compiled
If sclpGetValue ("grammar") <> "" Then
	Select Case LCase (sclpGetValue ("v"))
		Case "3"
			Select Case LCase (sclpGetValue ("target"))
				Case "zx81"
					writeGrammarZX81 sclpGetValue ("grammar")
					Print "wrote the grammar of MTE MK1_81 to " & sclpGetValue ("grammar")
				Case "", "zx", "cpc"
					writeGrammarV32 sclpGetValue ("grammar")
					Print "wrote the grammar of MK1 v3.2 to " & sclpGetValue ("grammar")
				Case Else
					Print "**ERROR** v=3 grammar= is only available for target=zx, cpc or zx81"
					End 1
			End Select
			End 0
		Case "3.1", "3_1", "31"
			writeGrammar sclpGetValue ("grammar")
			Print "wrote the grammar of MK1 v3.1 to " & sclpGetValue ("grammar")
			End 0
		Case "4.x", "4_x", "4x"
			v4x = -1
			writeGrammar sclpGetValue ("grammar")
			Print "wrote the grammar of MK1 v4.x to " & sclpGetValue ("grammar")
			End 0
		Case "4.5", "4_5", "45"
			v4x = -1: v45 = -1
			writeGrammar sclpGetValue ("grammar")
			Print "wrote the grammar of MK1 v4.5 to " & sclpGetValue ("grammar")
			End 0
		Case "4.6", "4_6", "46"
			v4x = -1: v45 = -1: v46 = -1
			writeGrammar sclpGetValue ("grammar")
			Print "wrote the grammar of MK1 v4.6 to " & sclpGetValue ("grammar")
			End 0
		Case "mk2v1"
			v4x = -1: v45 = -1: v46 = -1: vmk2 = -1
			writeGrammar sclpGetValue ("grammar")
			Print "wrote the grammar of MK2 v1 to " & sclpGetValue ("grammar")
			End 0
		Case "5.x", "5_x", "5x"
			MSC5.writeGrammar5 sclpGetValue ("grammar")
			Print "wrote the grammar of MTE MK1 v5 to " & sclpGetValue ("grammar")
			End 0
		Case Else
			Print "**ERROR** grammar= is only available for v=3, v=3.1, v=4.X, v=4.5 and v=5.X"
			End 1
	End Select
End If

' (v=3_100 output=c is for every target)
If sclpGetValue ("v") = "3_100" Or sclpGetValue ("v") = "3.100" Then mandatory (2) = "v"
If Not sclpCheck (mandatory ()) Then usage: End 

debug = (sclpGetValue ("debug") <> "")
textdebug = (sclpGetValue ("textdebug") <> "")
parseCommaSeparatedString sclpGetValue ("in"), fileIns ()

interpreterFn = sclpGetValue("interpreter")
If interpreterFn = "" Then interpreterFn = "msci.asm"

' v=3.1 (or 3_1, 31): MK1 v3.1. Anything else as before (3, 4, 5...)
Select Case LCase (sclpGetValue ("v"))
	Case "3.1", "3_1", "31"
		v31 = -1: outV = 3
		entOff = 4: fireOff = 5: hdrSize = 4
		Print "(MK1 v3.1) ";
	Case "4.x", "4_x", "4x"
		' MK1 v4.x (4.0, 4.5...): v3.1's interpreter and index, for the ZX or
		' the CPC, without v3.1's items, with SWAP and RECHARGE
		v31 = -1: v4x = -1: vName = "MK1 v4.x": outV = 3
		entOff = 4: fireOff = 5: hdrSize = 4
		Print "(MK1 v4.x) ";
	Case "4.5", "4_5", "45"
		' MK1 v4.5: v4.x's, and its own: sections 3 PLAYER GETS COIN and 4
		' PLAYER KILLS ENEMY (so the screens start at 6), variables, commands
		v31 = -1: v4x = -1: v45 = -1: vName = "MK1 v4.5": outV = 3
		entOff = 6: fireOff = 7: hdrSize = 6
		Print "(MK1 v4.5) ";
	Case "4.6", "4_6", "46"
		' MK1 v4.6: v4.5's, and TEXT BOX "..." (texts packed in 5 bits, in
		' text=) and DEFINE TEXT NAME "..." (their offsets in texts=)
		v31 = -1: v4x = -1: v45 = -1: v46 = -1: vName = "MK1 v4.6": outV = 3
		entOff = 6: fireOff = 7: hdrSize = 6
		Print "(MK1 v4.6) ";
	Case "mk2v1"
		' MK2 v1: v4.6's, with MK2's items, containers, floating objects
		' and timer; its sections (PLAYER KILLS ENEMY 4, ON TIMER OFF 6)
		' and screens from 8
		v31 = -1: v4x = -1: v45 = -1: v46 = -1: vmk2 = -1: vName = "MK2 v1": outV = 3
		entOff = 8: fireOff = 9: hdrSize = 8
		' rampage: the bytecode in RAM page SCRIPT_PAGE (the ZX 128K)
		mk2Rampage = (sclpGetValue ("rampage") <> "")
		Print "(MK2 v1) ";
	Case "3_100", "3.100"
		v3100 = -1: outV = 3100
		Print "(MK1 v3.100) ";
	Case Else
		outV = Val(sclpGetValue("v"))
End Select
outT = SPECCY: If sclpGetValue("target") = "cpc" Then outT = CPC
If sclpGetValue("target") = "gb" Then outT = GB
If sclpGetValue("target") = "c64" Then outT = C64
If sclpGetValue("target") = "zx81" Then outT = ZX81
noIndexed = (sclpGetValue("noindexed") <> "")
fastNPant = (sclpGetValue("fastnpant") <> "")
jumptable = (sclpGetValue("jumptable") <> "")
banked = (sclpGetValue("banked") <> "")
If v31 And (jumptable Or banked) Then Print "**ERROR** jumptable and banked are not available in " & vName: End 1
If (v3100 Or outT = GB Or outT = C64 Or outT = ZX81) And banked Then Print "**ERROR** banked is only for the ZX Spectrum's and the CPC's interpreter": End 1

' v=3_100 output=c: the interpreter is the engine's; msc-config.h and
' msc-scripts.h for it
If v3100 Then
	If LCase (sclpGetValue ("output")) <> "c" Then Print "**ERROR** v=3_100 needs output=c": End 1
	If jumptable Then Print "**ERROR** jumptable makes no sense with output=c": End 1
	If interpreterFn = "msci.asm" Then interpreterFn = "msc-config.h"
	scriptsFn = sclpGetValue ("scripts")
	If scriptsFn = "" Then scriptsFn = "msc-scripts.h"
	openCScripts
ElseIf LCase (sclpGetValue ("output")) = "c" Then
	Print "**ERROR** output=c needs v=3_100": End 1
End If
If outT = C64 And outV <> 3 Then Print "**ERROR** target=c64 needs v=3": End 1
If outT = ZX81 Then
	If outV <> 3 Or v31 Then Print "**ERROR** target=zx81 needs v=3": End 1
	' There is no index: the interpreter has a table with the sections used
	jumptable = -1: hdrSize = 0
	If interpreterFn = "msci.asm" Then interpreterFn = "msc.h"
End If
If outT = GB And Not v3100 And outV <> 3 Then Print "**ERROR** target=gb needs v=3 (or v=3_100 output=c)": End 1

allOpcodes = (sclpGetValue ("allopcodes") <> "")
If allOpcodes And Not v3100 And outT <> GB Then Print "**ERROR** allopcodes needs target=gb or output=c": End 1
textRes = (sclpGetValue ("textres") <> "")
If textRes And Not v3100 Then Print "**ERROR** textres needs v=3_100 output=c": End 1
If sclpGetValue ("flags") <> "" Then maxFlags = Val (sclpGetValue ("flags"))

fileText = sclpGetValue ("text")
If fileText = "" Then fileText = "text.bin"
textBinName = fileText

lastTextOffset = 0
textPoolIndex = 0
textWidth = 24
If sclpGetValue ("textwidth") <> "" Then textWidth = Val (sclpGetValue ("textwidth"))
' (v3.100: it wins over the scripts' TEXT WIDTH)
If v3100 And Val (sclpGetValue ("textwidth")) > 0 Then forcedTextWidth = textWidth

i = 0: While i < 127 And fileIns(i) <> ""
	curLineNo = 0
	resetAliases 
	maxPants = Val (sclpGetValue ("rooms"))
	If outT = ZX81 And maxPants = 0 Then maxPants = (uBound (sectOffs) + 1 - ENTERING_INDEX_OFFSET) \ 2	' It needs no more

	fIn = FreeFile
	Open fileIns(i) For Input As #fIn
	Print "Processing " & fileIns(i)
	processScript (fIn)
	Close #fIn

		If errorCount = 0 Then
			writeScript fileIns(i) & ".bin"
			If v3100 Then writeCScript fScripts, fileIns (i)
		Else
			Print "NOT writing " & fileIns(i) & ".bin because of errors"
		End If

	If debug Then debugPrintAliases

	i = i + 1
Wend 

'' Export encoded texts (if any)
If textPoolIndex > 0 Then 
	Print "Exporting encoded text"
	writeTexts fileText
End If
If sclpGetValue ("texts") <> "" Then
	Dim As Integer fTexts = FreeFile
	Open sclpGetValue ("texts") For Output As #fTexts
	Print #fTexts, "// texts.h - The script's DEFINE TEXTs: offsets in its texts (msc4)"
	Print #fTexts, ""
	Print #fTexts, namedTexts;
	Close #fTexts
End If

	'' If there were errors, do not generate the interpreter: it would
	'' not match the (missing) bytecode.

	If errorCount > 0 Then
		Print "*** " & errorCount & " ERROR(S) FOUND! Not writing the interpreter. ***"
		If v3100 Then Close #fScripts: Kill scriptsFn
		End 1
	End If

	If v31 Then
		' MK1 v3.1: one header, assets/msc.h, with the bytecode and its
		' interpreter (only the opcodes the script uses)
		If interpreterFn = "msci.asm" Then interpreterFn = "msc.h"
		writeV31Interpreter interpreterFn
		End 0
	End If

	If v3100 Then
		' MK1 v3.100: the interpreter is the engine's
		closeCScripts fileIns (), i
		Print "DONE!"
		End 0
	End If

	If outT = GB Then
		tplLoad
		tplCheckOpcodes
		If errorCount > 0 Then Print "*** " & errorCount & " ERROR(S) FOUND! Not writing the interpreter. ***": End 1
		If allOpcodes Then
			' (debug: every opcode the template has)
			For i = 0 To 255
				AU (i) = -1: CU (i) = -1: LV (i) = -1: RV (i) = -1
			Next i
		End If
		Print "Writing interpreter"
		fOut = FreeFile
		Open interpreterFn For Output As #fOut
		generateInterpreter fOut
		Close #fOut
		Print "DONE!"
		End 0
	End If


	If outT = C64 Then
		c64Check
		If errorCount > 0 Then Print "*** " & errorCount & " ERROR(S) FOUND! Not writing the interpreter. ***": End 1
		Print "Writing interpreter"
		fOut = FreeFile
		Open interpreterFn For Output As #fOut
		writeInterpreterC64 fOut
		Close #fOut
		Print "DONE!"
		End 0
	End If


	If outT = ZX81 Then
		z81Check i
		If errorCount > 0 Then Print "*** " & errorCount & " ERROR(S) FOUND! Not writing the interpreter. ***": End 1
		Print "Writing interpreter"
		fOut = FreeFile
		Open interpreterFn For Output As #fOut
		writeInterpreterZX81 fOut
		Close #fOut
		Print "DONE!"
		End 0
	End If


'' GENERATE INTERPRETER
'' Only output conditions & actios for opcodes in AU and CU.

' v=3: only the special variables which are read get code, not the plain
' numbers which happen to be the same
If outV = 3 Then
	For i = 0 To 255: RV (i) = flagRead (i): Next i
End If

Print "Writing interpreter"

fOut = FreeFile
Open interpreterFn For Output As #fOut

writeAssemblyString fOut, "defc PLAYER_LIFE=99 ;; Find a way to solve this"
writeAssemblyString fOut, "; Imports|XREF _flags|XREF _n_pant|XREF _on_pant|XREF _gpx|XREF _gpy|XREF _tpx|XREF _tpy|XREF _tat|XREF _tqt|XREF _player|XREF _attr_2|XREF qtile_do|XREF set_map_tile_do|XREF _draw_coloured_tile|XREF __x|XREF __y|XREF __t|XREF __n|XREF _comportamiento_tiles|XREF _map_attr|XREF _peta_el_beeper|XREF _do_extern_action|XREF draw_line_of_text|XREF _hotspot_t|XREF _scenery_info|XREF __en_t|XREF _enit|XREF __en_x|XREF __en_y|XREF _script_param"

If AU(&H6E) Then writeAssemblyString fOut, "; MULTI_LEVEL|XREF _warp_level|XREF _warp_n_pant|XREF _warp_x|XREF _warp_y"
If RV(&HE5) Then writeAssemblyString fOut, "XREF _level"
If RV(&HE4) Or LV(&HE4) Or AU(&H71) Then writeAssemblyString fOut, "; TIMER|XREF _timer_t"
If AU(&H71) Then writeAssemblyString fOut, "XREF _timer_lapse|XREF _timer_count"
If AU(&H72) Or AU(&H73) Then writeAssemblyString fOut, "XREF _timer_on"
If CU(&H40) Or CU(&H41) Or AU(&H75) Or AU(&H76) Or AU(&H77) Or RV(&HE3) Or LV(&HE3) Or RV(&HE2) Then writeAssemblyString fOut, "; ITEMSET|XREF _items|XREF _items_sel|XREF _items_has|XREF _items_sel_is|XREF _items_add|XREF _items_remove|XREF _items_slot|XREF _items_t|XREF _items_set_slot"
If AU(&H78) Then writeAssemblyString fOut, "; CONTAINERS|XREF _items_slot|XREF _items_t|XREF _rdb|XREF _containers_add"
If AU(&H79) Then writeAssemblyString fOut, "XREF _storage_run"
If AU(&H7A) Then writeAssemblyString fOut, "; MENU|XREF _menu_flag|XREF _menu_n|XREF _menu_i|XREF _menu_cond|XREF _menu_off|XREF _menu_run"
If AU(&H7B) Then writeAssemblyString fOut, "XREF _tb_n|XREF _tb_text"
If AU(&H7C) Then writeAssemblyString fOut, "XREF _tb_speaker_override"
If AU(&H7D) Then writeAssemblyString fOut, "XREF _ui_redraw"
If AU(&H74) Then writeAssemblyString fOut, "; FIRE ZONE|XREF _fzx1|XREF _fzy1|XREF _fzx2|XREF _fzy2|XREF _f_zone_ac"
If RV(&HE6) Or AU(&HE6) Then writeAssemblyString fOut, "; 5bit text decoder|XREF _run_text_box"
If RV(&HE6) Then writeAssemblyString fOut, "; Dialogs|XREF _addr1|XREF _addr2|XREF _addr3|XREF _run_dialog"

writeAssemblyString fOut, "XREF script_bytecode"

If outT = SPECCY Then
	writeAssemblyString fOut, "; Target SPECCY|LIB SPUpdateNow"
Else
	writeAssemblyString fOut, "; Target CPC|XREF _cpc_UpdateNow"
End If

writeAssemblyString fOut, "; Exports|XDEF _script_do|XDEF _script_n|XDEF _script_result"
writeAssemblyString fOut, "._script_n|defw 0|._script_result|defb 0"
writeAssemblyString fOut, "; Script pointer|.script|defw 0"
writeAssemblyString fOut, "; Skip to next clausule|.skip|defw 0"
writeAssemblyString fOut, "; Coordinate pair|.sc_x|defb 0|.sc_y|defb 0"
writeAssemblyString fOut, "; From the engine|._script_tx|defb 0|._script_ty|defb 0|._script_tn|defb 0"
writeAssemblyString fOut, "; Control|.sc_terminado|defb 0"

If jumptable Then

	'' Mixed jump based script interpreter

	' Generate jump table

	writeAssemblyString fOut, ".script_jump_table|ld  a, (_script_n)"

	isEntering = -1: room = 0
	For i = ENTERING_INDEX_OFFSET To ENTERING_INDEX_OFFSET + maxPants * 2 - 1
		If sectOffs (i) >= 0 Then
			If isEntering Then 
				writeAssemblyString fOut, "; ENTERING " & room 
			Else
				writeAssemblyString fOut, "; FIRE @   " & room 
			End If

			writeAssemblyString fOut, "ld  hl, 0x" & Hex (sectOffs (i) + ENTERING_INDEX_OFFSET*2, 4) & "|cp  " & i & "|ret z"
		End If
		isEntering = Not isEntering: If isEntering Then room = room + 1
	Next i

	writeAssemblyString fOut, "ld  a, 0xff|ret"	

	' Common code

	writeAssemblyString fOut, "._script_do"
	writeAssemblyString fOut, "ld  a, (_script_n)|cp  " & ENTERING_INDEX_OFFSET & "|jr  nc, get_from_jump_table"
	writeAssemblyString fOut, ".get_from_index|; Point to offset in script index|ld  hl, (_script_n)|add hl, hl|ld  bc, script_bytecode|add hl, bc"
	writeAssemblyString fOut, "; Read offset|ld  a, (hl)|inc hl|ld  h, (hl)|ld  l, a"
	writeAssemblyString fOut, ";  If zero do abort|or  h|ret z"
	writeAssemblyString fOut, "jr make_pointer"
	writeAssemblyString fOut, ".get_from_jump_table|call script_jump_table"
	writeAssemblyString fOut, "; If no script, A = 0xff|cp 0xff|ret z"
	writeAssemblyString fOut, ".make_pointer|; Make & store pointer"
	writeAssemblyString fOut, "ld  bc, script_bytecode|add hl, bc|ld  (script), hl"

Else

	'' Purely index based script interpreter 

	writeAssemblyString fOut, "._script_do"
	writeAssemblyString fOut, "; Point to offset in script index|ld  hl, (_script_n)|add hl, hl|ld  bc, script_bytecode|add hl, bc"
	writeAssemblyString fOut, "; Read offset|ld  a, (hl)|inc hl|ld  h, (hl)|ld  l, a"
	writeAssemblyString fOut, ";  If zero do abort|or  h|ret z"
	writeAssemblyString fOut, "; Make & store pointer|add hl, bc|ld  (script), hl"

End If

'' Common interpreter

writeAssemblyString fOut, ".script_loop|; Calculate address of next clausule"
writeAssemblyString fOut, "ld  hl, (script)|push hl"
writeAssemblyString fOut, "call read_byte 		; A = clausule size|ld  b, 0|ld  c, a"
writeAssemblyString fOut, "pop hl|add hl, bc|ld  (skip), hl"
writeAssemblyString fOut, "cp  0xFF 			; End of section?|ret z"
writeAssemblyString fOut, "; Process conditions|.script_clausule|call read_byte 		;A = opcode"
writeAssemblyString fOut, "; If we get to 0xFF (THEN), jump to actions|cp  0xFF|jp  z, script_actions"
writeAssemblyString fOut, ";;; Decode OPCODE & jump to interpreter"

'' Generate interpreter for IFS

If CU(&H40) Then writeAssemblyString fOut, ";; OPCODE 0x40|;; IF ITEM T|cp  0x40|jr  nz, copcode_40_end|.copcode_40|call read_vbyte|ld  (_items_t), a|call _items_has|ld  a, l|or  a|jp  z, skip_clausule|jp  script_clausule|.copcode_40_end"
If CU(&H41) Then writeAssemblyString fOut, ";; OPCODE 0x41|;; IF SEL_ITEM T|cp  0x41|jr  nz, copcode_41_end|.copcode_41|call read_vbyte|ld  (_items_t), a|call _items_sel_is|ld  a, l|or  a|jp  z, skip_clausule|jp  script_clausule|.copcode_41_end"
If CU(&H01) Then writeAssemblyString fOut, ";; OPCODE 0x01|;; IF A = B|cp  0x01|jr  nz, copcode_01_end|.copcode_01|call read_vbyte|ld  b, a|call read_vbyte|cp  b|jp  nz, skip_clausule|jp  script_clausule|.copcode_01_end"
If CU(&H02) Then writeAssemblyString fOut, ";; OPCODE 0x02|;; IF A < B|cp  0x02|jr  nz, copcode_02_end|.copcode_02|call read_vbyte|ld  c, a|call read_vbyte|ld  b, a|ld  a, c|cp  b|jp  nc, skip_clausule|jp  script_clausule|.copcode_02_end"
If CU(&H03) Then writeAssemblyString fOut, ";; OPCODE 0x03|;; IF A >= B|cp  0x03|jr  nz, copcode_03_end|.copcode_03|call read_vbyte|ld  c, a|call read_vbyte|ld  b, a|ld  a, c|cp  b|jp  c, skip_clausule|jp  script_clausule|.copcode_03_end"
If CU(&H04) Then writeAssemblyString fOut, ";; OPCODE 0x04|;; IF A <> B|cp  0x04|jr  nz, copcode_04_end|.copcode_04|call read_vbyte|ld  b, a|call read_vbyte|cp  b|jp  z, skip_clausule|jp  script_clausule|.copcode_04_end"
If CU(&H05) Then writeAssemblyString fOut, ";; OPCODE 0x05|;; IF NPANT = N|cp  0x05|jr  nz, copcode_05_end|.copcode_05|call read_vbyte|ld  b, a|ld  a, (_n_pant)|cp  b|jr  nz, skip_clausule|jp script_clausule|.copcode_05_end"
If CU(&H21) Then writeAssemblyString fOut, ";; OPCODE 0x21|;; IF PLAYER IN_X (X1, X2)|cp  0x21|jr  nz, copcode_21_end|.copcode_21|;; gpx < X1 -> exit|call read_vbyte|ld  c, a|ld  a, (_gpx)|cp  c|jp  c, skip_clausule|;; X2 < gpx -> exit|ld  a, (_gpx)|ld  c, a|call read_vbyte|cp  c|jp  c, skip_clausule|jp  script_clausule|.copcode_21_end"
If CU(&H22) Then writeAssemblyString fOut, ";; OPCODE 0x22|;; IF PLAYER IN_Y (Y1, Y2)|cp  0x22|jr  nz, copcode_22_end|.copcode_22|;; gpy < Y1 -> exit|call read_vbyte|ld  c, a|ld  a, (_gpy)|cp  c|jp  c, skip_clausule|;; Y2 < gpy -> exit|ld  a, (_gpy)|ld  c, a|call read_vbyte|cp  c|jp  c, skip_clausule|jp  script_clausule|.copcode_22_end"
If CU(&H23) Then writeAssemblyString fOut, ";; OPCODE 0x23|;; IF PLAYER AT (X, Y)|cp  0x23|jr  nz, copcode_23_end|.opcode23|;; (gpx + 8) >> 4 != X -> exit|ld  a, (_tpx)|ld  c, a|call read_vbyte|cp  c|jp  nz, skip_clausule|;; (gpy + 8) >> 4 != Y -> exit|ld  a, (_tpy)|ld  c, a|call read_vbyte|cp  c|jp  nz, skip_clausule|jp  script_clausule|.copcode_23_end"
	If CU(&H24) Then writeAssemblyString fOut, ";; OPCODE 0x24|;; IF PLAYER FALLING (vy > 0 and not possee)|cp  0x24|jr  nz, copcode_24_end|.copcode_24|ld  hl, (_player + 8) 	; player.vy|ld  a, h|and 0x80|jp  nz, copcode_24_false	; vy < 0|ld  a, l|or  a|jp  nz, copcode_24_moving|ld  a, h|or  a|jp  z, copcode_24_false	; vy == 0|.copcode_24_moving|ld  a, (_player + 26) 	; player.possee|or  a|jp  nz, skip_clausule	; standing on something|jp  script_clausule|.copcode_24_false|jp  skip_clausule|.copcode_24_end"
	If CU(&H25) Then writeAssemblyString fOut, ";; OPCODE 0x25|;; IF PLAYER NOT FALLING (vy <= 0 or possee)|cp  0x25|jr  nz, copcode_25_end|.copcode_25|ld  a, (_player + 26) 	; player.possee|or  a|jp  nz, script_clausule	; standing on something|ld  hl, (_player + 8) 	; player.vy|ld  a, h|and 0x80|jp  nz, script_clausule	; vy < 0|ld  a, l|or  a|jp  nz, skip_clausule	; vy > 0|ld  a, h|or  a|jp  nz, skip_clausule	; vy > 0|jp  script_clausule	; vy == 0|.copcode_25_end"
If CU(&H26) Then writeAssemblyString fOut, ";; OPCODE 0x26|;; PLAYER_STILL|cp  0x26|jr  nz, copcode_26_end|.copcode_26|ld  a, (_player + 6) 	; player.vx LSB|ld  hl, _player + 7	; player.vx MSB|or  (hl)|ld  hl, _player + 8 	; player.vy LSB|or  (hl)|ld  hl, _player + 9 	; player.vy MSB|or  (hl)|jp  nz, skip_clausule|jp  script_clausule|.copcode_26_end"
	If CU(&HF0) Then writeAssemblyString fOut, ";; OPCODE 0xF0|;; TRUE|cp  0xf0|jr  nz, copcode_F0_end|.copcode_F0|jp  script_clausule|.copcode_F0_end"
' (removed: dead opcode; TILE AT / BEH AT are expressions now)
' (removed: dead opcode; TILE AT / BEH AT are expressions now)
'

writeAssemblyString fOut, ";; UNKNOWN|jp  script_clausule"
writeAssemblyString fOut, ".skip_clausule|ld  hl, (skip)|ld  (script), hl|jp  script_loop"
writeAssemblyString fOut, "; Process actions|.script_actions|call read_byte 		;A = opcode"
writeAssemblyString fOut, "; If we get to 0xFF (END), jump to next clausule|cp  0xFF|jp  z, script_loop"
writeAssemblyString fOut, ";;; Decode OPCODE & jump to interpreter"

'' Generate interpreter for ACTIONS

If AU(&H00) Then writeAssemblyString fOut, ";; OPCODE 0x00|;; FLAGS[N] = V|cp  0x00|jr  nz, aopcode_00_end|.aopcode_00|call read_i_v		; HL -> FLAGS[N], A -> V|ld  (hl), a|jp  script_actions|.aopcode_00_end"
If AU(&H01) Then writeAssemblyString fOut, ";; OPCODE 0x01|;; FLAGS[N] += V|cp  0x01|jr  nz, aopcode_01_end|.aopcode_01|call read_i_v		; HL -> FLAGS[N], A -> V|ld  b, (hl)|add b|ld  (hl), a|jp  script_actions|.aopcode_01_end"
If AU(&H02) Then writeAssemblyString fOut, ";; OPCODE 0x02|;; FLAGS[N] -= V|cp  0x02|jr  nz, aopcode_02_end|.aopcode_02|call read_i_v		; HL -> FLAGS[N], A -> V|ld  b, a|ld  a, (hl)|sub b|ld  (hl), a|jp  script_actions|.aopcode_02_end"
If AU(&H20) Then writeAssemblyString fOut, ";; OPCODE 0x20|;; SET TILE (X, Y) = T|cp  0x20|jr  nz, aopcode_20_end|.aopcode_20|call read_x_y|call read_vbyte|ld  (__t), a|ld  b, 0|ld  c, a|ld  hl, _comportamiento_tiles|add hl, bc|ld  a, (hl)|ld  (__n), a|ld  a, (sc_x)|ld  (__x), a|ld  c, a|ld  a, (sc_y)|ld  (__y), a|call set_map_tile_do|jp  script_actions|.aopcode_20_end"
If AU(&H21) Then writeAssemblyString fOut, ";; OPCODE 0x21|;; SET BEH (X, Y) = B|cp  0x21|jr  nz, aopcode_21_end|.aopcode_21|call read_x_y|ld  a, (sc_x)|ld  c, a|ld  a, (sc_y)|ld  b, a|sla a|sla a|sla a|sla a|sub b|add c|ld  b, 0|ld  c, a|call read_vbyte|ld  hl, _map_attr|add hl, bc|ld  (hl), a|jp  script_actions|.aopcode_21_end"
If AU(&H22) Then writeAssemblyString fOut, ";; OPCODE 0x22|;; DECOS XY T XY T ... 0xFF|cp  0x22|jr  nz, aopcode_22_end|.aopcode_22|call read_byte|cp  0xff|jr  z, aopcode_22_end|ld  (__t), a|ld  b, 0|ld  c, a|ld  hl, _comportamiento_tiles|add hl, bc|ld  a, (hl)|ld  (__n), a|call read_byte|ld  b, a|and 0xf|ld  c, a|ld  (__x), a|ld  a, b|srl a|srl a|srl a|srl a|ld  (__y), a|call set_map_tile_do|jr  aopcode_22|.aopcode_22_end"
If AU(&H30) Then writeAssemblyString fOut, ";; OPCODE 0x30|;; GET ITEM SET $F <- [FILL I]|cp  0x30|jr  nz, aopcode_30_end|.aopcode_30|;; Get LValue: Flag to modify|call read_vbyte|ld  b, 0|ld  c, a|ld  hl, _flags|add hl, bc|; No item in slot?|ld  a, (_flags + " & itemSlot & ")|cp  " & itemEmpty & "|jr  nz, aopcode_30_end|; Write 1 to LValue|inc a|ld  (hl), a|; Assign item|ld  a, (_tqt)|ld  (_flags + " & itemSlot & "), a|; Clear from screen|xor a|ld  (__n), a|ld  (__t), a|ld  a, (_tpx)|ld  c, a|ld  (__x), a|ld  a, (_tpy)|ld  (__y), a|call set_map_tile_do|jp  script_actions|.aopcode_30_end"
If AU(&H50) Then writeAssemblyString fOut, ";; OPCODE 0x50|;; PRINT TILE (X, Y) = N|cp  0x50|jr  nz, aopcode_50_end|.aopcode_50|call read_vbyte|ld  h, 0|ld  l, a|push hl|call read_vbyte|ld  h, 0|ld  l, a|push hl|call read_vbyte|ld  h, 0|ld  l, a|push hl|call _draw_coloured_tile|pop bc|pop bc|pop bc|jp  script_actions|.aopcode_50_end"
If AU(&H6E) Then writeAssemblyString fOut, ";; OPCODE 0x6E|;; WARP TO LEVEL L, N, X, Y|cp  0x6E|jr  nz, aopcode_6E_end|.aopcode_6E|call read_vbyte|ld  (_warp_level), a|call read_vbyte|ld  (_warp_n_pant), a|call read_vbyte|ld  (_warp_x), a|call read_vbyte|ld  (_warp_y), a|jp  script_actions|.aopcode_6E_end"
If AU(&H75) Then writeAssemblyString fOut, ";; OPCODE 0x75|;; SET ITEM T|cp  0x75|jr  nz, aopcode_75_end|.aopcode_75|call read_vbyte|ld  (_items_t), a|call _items_add|jp  script_actions|.aopcode_75_end"
If AU(&H76) Then writeAssemblyString fOut, ";; OPCODE 0x76|;; REMOVE ITEM T|cp  0x76|jr  nz, aopcode_76_end|.aopcode_76|call read_vbyte|ld  (_items_t), a|call _items_remove|jp  script_actions|.aopcode_76_end"
If AU(&H77) Then writeAssemblyString fOut, ";; OPCODE 0x77|;; SET ITEM S = T|cp  0x77|jr  nz, aopcode_77_end|.aopcode_77|call read_vbyte|ld  (_items_slot), a|call read_vbyte|ld  (_items_t), a|call _items_set_slot|jp  script_actions|.aopcode_77_end"
If AU(&H78) Then writeAssemblyString fOut, ";; OPCODE 0x78|;; ADD CONTAINER F, X, Y|cp  0x78|jr  nz, aopcode_78_end|.aopcode_78|call read_vbyte|ld  (_items_slot), a|call read_vbyte|ld  (_items_t), a|call read_vbyte|ld  (_rdb), a|call _containers_add|jp  script_actions|.aopcode_78_end"
If AU(&H79) Then writeAssemblyString fOut, ";; OPCODE 0x79|;; STORAGE|cp  0x79|jr  nz, aopcode_79_end|.aopcode_79|call _storage_run|jp  script_actions|.aopcode_79_end"
If AU(&H7A) Then writeAssemblyString fOut, ";; OPCODE 0x7A|;; MENU F N (COND LSB MSB) * N|cp  0x7A|jp  nz, aopcode_7A_end|.aopcode_7A|call read_vbyte|ld  (_menu_flag), a|call read_byte|ld  (_menu_n), a|xor a|ld  (_menu_i), a|.aopcode_7A_loop|ld  a, (_menu_i)|ld  hl, _menu_n|cp  (hl)|jp  z, aopcode_7A_run|call read_byte|ld  e, a|ld  a, (_menu_i)|ld  c, a|ld  b, 0|ld  hl, _menu_cond|add hl, bc|ld  (hl), e|call read_byte|push af|call read_byte|ld  d, a|pop af|ld  e, a|ld  a, (_menu_i)|add a, a|ld  c, a|ld  b, 0|ld  hl, _menu_off|add hl, bc|ld  (hl), e|inc hl|ld  (hl), d|ld  hl, _menu_i|inc (hl)|jp  aopcode_7A_loop|.aopcode_7A_run|call _menu_run|ld  e, l|ld  a, (_menu_flag)|ld  c, a|ld  b, 0|ld  hl, _flags|add hl, bc|ld  (hl), e|jp  script_actions|.aopcode_7A_end"
If AU(&H7B) Then writeAssemblyString fOut, ";; OPCODE 0x7B|;; TEXT N|cp  0x7B|jr  nz, aopcode_7B_end|.aopcode_7B|call read_byte|push af|call read_byte|ld  h, a|pop af|ld  l, a|ld  (_tb_n), hl|call _tb_text|jp  script_actions|.aopcode_7B_end"
If AU(&H7C) Then writeAssemblyString fOut, ";; OPCODE 0x7C|;; SPEAKER N|cp  0x7C|jr  nz, aopcode_7C_end|.aopcode_7C|call read_vbyte|ld  (_tb_speaker_override), a|jp  script_actions|.aopcode_7C_end"
If AU(&H7D) Then writeAssemblyString fOut, ";; OPCODE 0x7D|;; REDRAW|cp  0x7D|jr  nz, aopcode_7D_end|.aopcode_7D|call _ui_redraw|jp  script_actions|.aopcode_7D_end"
If AU(&H71) Then writeAssemblyString fOut, ";; OPCODE 0x71|;; SET TIMER V, LAPSE|cp  0x71|jr  nz, aopcode_71_end|.aopcode_71|call read_vbyte|ld  (_timer_t), a|call read_vbyte|ld  (_timer_lapse), a|xor a|ld  (_timer_count), a|jp  script_actions|.aopcode_71_end"
If AU(&H72) Then writeAssemblyString fOut, ";; OPCODE 0x72|;; TIMER START|cp  0x72|jr  nz, aopcode_72_end|.aopcode_72|ld  a, 1|ld  (_timer_on), a|jp  script_actions|.aopcode_72_end"
If AU(&H73) Then writeAssemblyString fOut, ";; OPCODE 0x73|;; TIMER STOP|cp  0x73|jr  nz, aopcode_73_end|.aopcode_73|xor a|ld  (_timer_on), a|jp  script_actions|.aopcode_73_end"
If AU(&H74) Then writeAssemblyString fOut, ";; OPCODE 0x74|;; SET FIRE ZONE X1, Y1, X2, Y2|cp  0x74|jr  nz, aopcode_74_end|.aopcode_74|call read_vbyte|ld  (_fzx1), a|ld  b, a|call read_vbyte|ld  (_fzy1), a|or  b|ld  b, a|call read_vbyte|ld  (_fzx2), a|or  b|ld  b, a|call read_vbyte|ld  (_fzy2), a|or  b|ld  (_f_zone_ac), a|jp  script_actions|.aopcode_74_end"
If AU(&H6D) Then writeAssemblyString fOut, ";; OPCODE 0x6D|;; WARP TO N, X, Y|cp  0x6D|jr  nz, aopcode_6D_end|.aopcode_6D|call read_vbyte|ld  (_n_pant), a|call read_vbyte|sla a|sla a|sla a|sla a|ld  (_gpx), a|call read_vbyte|sla a|sla a|sla a|sla a|ld  (_gpy), a|jp  script_actions|.aopcode_6D_end"
If AU(&HE0) Then writeAssemblyString fOut, ";; OPCODE 0xE0|;; SOUND N|cp  0xE0|jr  nz, aopcode_E0_end|.aopcode_E0|call read_vbyte|ld  h, 0|ld  l, a|call _peta_el_beeper|jp  script_actions|.aopcode_E0_end"
If AU(&HE1) Then 
	If outT = SPECCY Then
		writeAssemblyString fOut, ";; OPCODE 0xE1|;; SHOW|cp  0xE1|jr  nz, aopcode_E1_end|.aopcode_E1|ld  hl, 1|push hl|call SPUpdateNow|pop bc|jp  script_actions|.aopcode_E1_end"
	Else
		writeAssemblyString fOut, ";; OPCODE 0xE1|;; SHOW|cp  0xE1|jr  nz, aopcode_E1_end|.aopcode_E1|ld  hl, 1|push hl|call _cpc_UpdateNow|pop bc|jp  script_actions|.aopcode_E1_end"
	End If
End If
If AU(&HE2) Then writeAssemblyString fOut, ";; OPCODE 0xE2|;; RECHARGE|cp  0xE2|jr  nz, aopcode_E2_end|.aopcode_E2|ld  a, PLAYER_LIFE|ld  (_player + 29), a 	; player.life LSB|xor a|ld  (_player + 30), a 	; player.life MSB|jp script_actions|.aopcode_E2_end"
If AU(&HE3) Then writeAssemblyString fOut, ";; OPCODE 0xE3|;; TEXT L <CHARS> 0|cp  0xE3|jr  nz, aopcode_E3_end|.aopcode_E3|call read_byte 			; String length|ld  b, 0|ld  c, a|add hl, bc 				; Move after the string|push hl|ld  hl, (script)|call draw_line_of_text|pop hl|ld  (script), hl 		; Get past the string|jp script_actions|.aopcode_E3_end"
If AU(&HE4) Then writeAssemblyString fOut, ";; OPCODE 0xE4|;; EXTERN N M|cp  0xE4|jr  nz, aopcode_E4_end|.aopcode_E4|call read_x_y|ld  a, (sc_x)|ld  h, 0|ld  l, a|push hl|ld  a, (sc_y)|ld  h, 0|ld  l, a|push hl|call _do_extern_action|pop bc|pop bc|jp script_actions|.aopcode_E4_end"
If AU(&HE5) Then writeAssemblyString fOut, ";; OPCODE 0xE5|;; PAUSE N|cp  0xE5|jr  nz, aopcode_E5_end|.aopcode_E5|call read_vbyte|ld  b, a|.aopcode_E5_loop|halt|djnz aopcode_E5_loop|jp script_actions|.aopcode_E5_end"
If AU(&HE6) Then writeAssemblyString fOut, ";; OPCODE 0xE6|;; TEXT BOX LSB MSB|cp  0xE6|jr  nz, aopcode_E6_end|.aopcode_E6|call read_addr|call _run_text_box|jp script_actions|.aopcode_E6_end"
If AU(&HF0) Then writeAssemblyString fOut, ";; OPCODE 0xF0|;; WIN GAME|cp  0xf0|jr  nz, aopcode_F0_end|.aopcode_F0|ld  a, 1|ld  (_script_result), a|ret|.aopcode_F0_end"
If AU(&HF1) Then writeAssemblyString fOut, ";; OPCODE 0xF1|;; GAME OVER|cp  0xf1|jr  nz, aopcode_F1_end|.aopcode_F1|ld  a, 2|ld  (_script_result), a|ret|.aopcode_F1_end"
If AU(&HF2) Then writeAssemblyString fOut, ";; OPCODE 0xF2|;; BREAK|cp  0xf2|jr  nz, aopcode_F2_end|.aopcode_F2|ret|.aopcode_F2_end"
If AU(&HF3) Then writeAssemblyString fOut, ";; OPCODE 0xF3|;; RERUN v|cp  0xf3|jr  nz, aopcode_F3_end|.aopcode_F3|call read_vbyte|ld  (_script_param), a|jp  _script_do|.aopcode_F3_end"
If AU(&HF4) Then writeAssemblyString fOut, ";; OPCODE 0xF4|;; CALL lsb msb|cp  0xf4|jr  nz, aopcode_F4_end|.aopcode_F4|call read_addr 	; Subroutine offset in HL|ex  de, hl 		; Subroutine offset in DE|; Save script pointer|ld  hl, (script)|push hl|; Calculate new script ponter|ld  hl, script_bytecode|add hl, de|ld  (script), hl|; Call this interpreter recursively!|call script_loop|; Restore script pointer|pop hl|ld  (script), hl|jp script_actions|.aopcode_F4_end"

''

writeAssemblyString fOut, ";; UNKNOWN|jp script_actions"
writeAssemblyString fOut, ";; Reads a byte from pointer, inc pointer, return value in A|.read_byte|ld  hl, (script)|ld  a, (hl)|inc hl|ld  (script), hl|ret"
writeAssemblyString fOut, ";; Reads a value (may be recursive flag), inc pointer, return value in A|;; New flags encoding is $FF means next value is flag (can be $FF, etc)|.read_vbyte|call read_byte|cp  0xff|jr  z, read_vbyte_rec|ret"
writeAssemblyString fOut, ".read_vbyte_rec|call read_vbyte"
If RV(&HFE) Then writeAssemblyString fOut, "; NPANT RVALUE|cp  0xFE|jr  nz, rvb_set_n_pant_done|ld  a, (_n_pant)|ret|.rvb_set_n_pant_done"
If RV(&HFD) Then writeAssemblyString fOut, "; PX RVALUE|cp  0xFD|jr  nz, rvb_set_gpx_done|ld  a, (_gpx)|ret|.rvb_set_gpx_done"
If RV(&HFC) Then writeAssemblyString fOut, "; PY RVALUE|cp  0xFC|jr  nz, rvb_set_gpy_done|ld  a, (_gpy)|ret|.rvb_set_gpy_done"
If RV(&HFB) Then writeAssemblyString fOut, "; KILLED RVALUE|cp  0xFB|jr  nz, rvb_set_player_killed_done|ld  a, (_player + 32) 	; player.killed|ret|.rvb_set_player_killed_done"
If RV(&HFA) Then writeAssemblyString fOut, "; OBJS RVALUE|cp  0xFA|jr  nz, rvb_set_player_objs_done|ld  a, (_player + 27) 	; player.objs|ret|.rvb_set_player_objs_done"
If RV(&HF9) Then writeAssemblyString fOut, "; LIFE RVALUE|cp  0xF9|jr  nz, rvb_set_player_life_done|ld  a, (_player + 29) 	; player.life MSB|ret|.rvb_set_player_life_done"
If RV(&HF8) Then writeAssemblyString fOut, "; TX RVALUE|cp  0xF8|jr  nz, rvb_set_tx_done|ld  a, (_tpx)|ret|.rvb_set_tx_done"
If RV(&HF7) Then writeAssemblyString fOut, "; TY RVALUE|cp  0xF7|jr  nz, rvb_set_ty_done|ld  a, (_tpy)|ret|.rvb_set_ty_done"
If RV(&HF6) Then writeAssemblyString fOut, "; TN RVALUE|cp  0xF6|jr  nz, rvb_set_tile_done|ld  a, (_tqt)|ret|.rvb_set_tile_done"
If RV(&HF5) Then writeAssemblyString fOut, "; HOTSPOT RVALUE|cp  0xF5|jr  nz, rvb_set_hotspot_done|ld  a, (_hotspot_t)|ret|.rvb_set_hotspot_done"
If RV(&HF0) Then writeAssemblyString fOut, "; HIDE_HOTSPOTS RVALUE|cp  0xF0|jr  nz, rvb_set_hide_hotspots_done|ld  a, (_scenery_info + 0)|ret|.rvb_set_hide_hotspots_done"
If RV(&HEF) Then writeAssemblyString fOut, "; DONT_MAKE_FANTIES RVALUE|cp  0xEF|jr  nz, rvb_set_dont_make_fanties_done|ld  a, (_scenery_info + 1)|ret|.rvb_set_dont_make_fanties_done"
If RV(&HEE) Then writeAssemblyString fOut, "; EN_T RVALUE|cp  0xEE|jr  nz, rvb_set_en_t_done|ld  a, (__en_t)|ret|.rvb_set_en_t_done"
If RV(&HED) Then writeAssemblyString fOut, "; EN_N RVALUE|cp  0xED|jr  nz, rvb_set_en_n_done|ld  a, (_enit)|ret|.rvb_set_en_n_done"
If RV(&HEC) Then writeAssemblyString fOut, "; EN_X RVALUE|cp  0xEC|jr  nz, rvb_set_en_x_done|ld  a, (__en_x)|ret|.rvb_set_en_x_done"
If RV(&HEB) Then writeAssemblyString fOut, "; EN_Y RVALUE|cp  0xEB|jr  nz, rvb_set_en_y_done|ld  a, (__en_y)|ret|.rvb_set_en_y_done"
If RV(&HEA) Then writeAssemblyString fOut, "; OPANT RVALUE|cp  0xEA|jr  nz, rvb_set_on_pant_done|ld  a, (_on_pant)|ret|.rvb_set_on_pant_done"
If RV(&HE3) Then writeAssemblyString fOut, "; SLOT_SELECTED RVALUE|cp  0xE3|jr  nz, rvb_set_slot_selected_done|ld  a, (_items_sel)|ret|.rvb_set_slot_selected_done"
If RV(&HE2) Then writeAssemblyString fOut, "; ITEM_SELECTED RVALUE|cp  0xE2|jr  nz, rvb_set_item_selected_done|ld  a, (_items_sel)|ld  e, a|ld  d, 0|ld  hl, _items|add hl, de|ld  a, (hl)|ret|.rvb_set_item_selected_done"
If RV(&HE4) Then writeAssemblyString fOut, "; TIMER RVALUE|cp  0xE4|jr  nz, rvb_set_timer_done|ld  a, (_timer_t)|ret|.rvb_set_timer_done"
If RV(&HE5) Then writeAssemblyString fOut, "; LEVEL RVALUE|cp  0xE5|jr  nz, rvb_set_level_done|ld  a, (_level)|ret|.rvb_set_level_done"
If RV(&HE9) Then writeAssemblyString fOut, "; PARAM RVALUE|cp  0xE9|jr  nz, rvb_set_script_param_done|ld  a, (_script_param)|ret|.rvb_set_script_param_done"
' TILE AT / BEH AT as a parameter of something which is using sc_x, sc_y (they are
' together): keep them. Only if the scripts do it
Dim As String atPush, atPop
If nestedAt Then atPush = "|; Inside something which uses sc_x, sc_y|ld  hl, (sc_x)|push hl": atPop = "|pop hl|ld  (sc_x), hl"
If RV(&HE8) Then writeAssemblyString fOut, "; TILE AT EXPRESION RVALUE|cp 0xE8|jr  nz, rvb_set_script_tile_at_done|push bc" & atPush & "|; Read two rvalues|call read_x_y|ld  a, (sc_x)|ld  c, a|ld  a, (sc_y)|call qtile_do|ld  a, l" & atPop & "|pop bc|ret|.rvb_set_script_tile_at_done"
If RV(&HE7) Then writeAssemblyString fOut, "; BEH AT EXPRESION RVALUE|cp 0xE7|jr  nz, rvb_set_script_beh_at_done|push bc" & atPush & "|; Read two rvalues|call read_x_y|ld  a, (sc_x)|ld  c, a|ld  a, (sc_y)|call _attr_2|ld  a, l" & atPop & "|pop bc|ret|.rvb_set_script_beh_at_done"
If RV(&HE6) Then writeAssemblyString fOut, "; DIALOG EXPRESION RVALUE|cp 0xE6|jr  nz, rvb_set_script_dialog_done|; Read three addresses|call read_addr|ld  (_addr1), hl|call read_addr|ld  (_addr2), hl|call read_addr|ld  (_addr3), hl|; this is a C function in the engine:|call _run_dialog|; run dialog returns result in L|ld  a, l|ret|.rvb_set_script_dialog_done"

writeAssemblyString fOut, "ld  d, 0|ld  e, a|ld  hl, _flags|add hl, de|ld  a, (hl)|ret"
writeAssemblyString fOut, ".read_x_y|call read_vbyte|ld  (sc_x), a|call read_vbyte|ld  (sc_y), a|ret"
IF AU(&HE6) Or AU(&H70) Or AU(&HF4) Or RV(&HE6) Or RV(&H70) Then writeAssemblyString fOut, ".read_addr|call read_byte|ld  c, a|call read_byte|ld  h, a|ld  l, c|ret"
writeAssemblyString fOut, ";; Read flag index and value, returns pointer in HL and value in A.|.read_i_v|call read_vbyte  		; Read flag index|ld  c, a|call read_vbyte 		; Read value|ld  (sc_y), a"
writeAssemblyString fOut, "ld  a, c  				; C = flag index"
If LV(&HFE) Then writeAssemblyString fOut, "; NPANT LVALUE|cp  0xFE|jr  nz, riv_set_n_pant_done|ld  hl, _n_pant|jr  read_i_v_cont|.riv_set_n_pant_done"
If LV(&HFD) Then writeAssemblyString fOut, "; PX LVALUE|cp  0xFD|jr  nz, riv_set_gpx_done|ld  hl, _gpx|jr  read_i_v_cont|.riv_set_gpx_done"
If LV(&HFC) Then writeAssemblyString fOut, "; PY LVALUE|cp  0xFC|jr  nz, riv_set_gpy_done|ld  hl, _gpy|jr  read_i_v_cont|.riv_set_gpy_done"
If LV(&HFB) Then writeAssemblyString fOut, "; KILLED LVALUE|cp  0xFB|jr  nz, riv_set_player_killed_done|ld  hl, _player + 32	; player.killed|jr  read_i_v_cont|.riv_set_player_killed_done"
If LV(&HFA) Then writeAssemblyString fOut, "; OBJS LVALUE|cp  0xFA|jr  nz, riv_set_player_objs_done|ld  hl, _player + 27	; player.objs|jr  read_i_v_cont|.riv_set_player_objs_done"
If LV(&HF9) Then writeAssemblyString fOut, "; LIFE LVALUE|cp  0xF9|jr  nz, riv_set_player_life_done|ld  hl, _player + 29	; player.life LSB|jr  read_i_v_cont|.riv_set_player_life_done"
If LV(&HF0) Then writeAssemblyString fOut, "; HIDE_HOTSPOTS LVALUE|cp  0xF0|jr  nz, riv_set_hide_hotspots_done|ld  hl, _scenery_info + 0	; scenery_info.hide_hotspots|jr  read_i_v_cont|.riv_set_hide_hotspots_done"
If LV(&HEF) Then writeAssemblyString fOut, "; DONT_MAKE_FANTIES LVALUE|cp  0xEF|jr  nz, riv_set_dont_make_fanties_done|ld  hl, _scenery_info + 1	; scenery_info.dont_make_rr|jr  read_i_v_cont|.riv_set_dont_make_fanties_done"
If LV(&HE3) Then writeAssemblyString fOut, "; SLOT_SELECTED LVALUE|cp  0xE3|jr  nz, riv_set_slot_selected_done|ld  hl, _items_sel|jr  read_i_v_cont|.riv_set_slot_selected_done"
If LV(&HE4) Then writeAssemblyString fOut, "; TIMER LVALUE|cp  0xE4|jr  nz, riv_set_timer_done|ld  hl, _timer_t|jr  read_i_v_cont|.riv_set_timer_done"
If LV(&HEE) Then writeAssemblyString fOut, "; EN_T LVALUE|cp  0xEE|jr  nz, riv_set_en_t_done|ld  hl, __en_t|jr  read_i_v_cont|.riv_set_en_t_done"
If LV(&HEC) Then writeAssemblyString fOut, "; EN_X LVALUE|cp  0xEC|jr  nz, riv_set_en_x_done|ld  hl, __en_x|jr  read_i_v_cont|.riv_set_en_x_done"
If LV(&HEB) Then writeAssemblyString fOut, "; EN_Y LVALUE|cp  0xEB|jr  nz, riv_set_en_y_done|ld  hl, __en_y|jr  read_i_v_cont|.riv_set_en_y_done"
If LV(&HEA) Then writeAssemblyString fOut, "; OPANT LVALUE|cp  0xEA|jr  nz, riv_set_on_pant_done|ld  hl, _on_pant|jr  read_i_v_cont|.riv_set_on_pant_done"
If LV(&HE9) Then writeAssemblyString fOut, "; PARAM LVALUE|cp  0xE9|jr  nz, riv_set_cript_param_done|ld  hl, _script_param|jr  read_i_v_cont|.riv_set_cript_param_done"

writeAssemblyString fOut, "ld  b, 0 				; BC = flag index|ld  hl, _flags|add hl, bc 				; HL -> FLAGS [X]"
writeAssemblyString fOut, ".read_i_v_cont|ld  a, (sc_y) 			; A = value|ret"

Close #fOut

Print "DONE!"
