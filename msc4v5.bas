' msc4v5.bas - msc4's v=5.X: the scripts of MTE MK1 v5 (La Churrera), in
' msc3_mk1's language (Mojon Script Compiler v3.98), with the interpreter in
' assembly instead of C.
'
' The language and the bytecode are msc3_mk1's (its source, almost as it was,
' is the parser below: same scripts.bin, same msc-config.h); msc.h, the
' interpreter, is written by writeInterpreter at the end.
' Copyleft 2014, 2019, 2022, 2026 The Mojon Twins

Namespace MSC5

' Nuevo compilador MojonTwins Script Compiler
' MT Engine MK1
' Copyleft 2014, 2019 The Mojon Twins

' Compilar con freeBasic (http://www.freebasic.net).

Const LIST_WORDS_SIZE = 128
Const LIST_ALIAS_SIZE = 255
Const MACRO_SIZE = 32
Const MAX_MACROS = 31

Dim Shared As Integer rampage

Dim Shared As String script ()
Dim Shared As Integer addresses ()
Dim Shared As Integer clausulasUsed (255)
Dim Shared As Integer actionsUsed (255)
Dim Shared As uByte myBin (16383)
Dim As uInteger maxClausuleSize
Dim Shared lP (LIST_WORDS_SIZE) As String
Dim Shared listaAlias (LIST_ALIAS_SIZE) As String
Dim Shared decoInclude As String
Dim Shared As Integer doIncludeDecos, decoFetch
Dim Shared As Byte decorated (255)
Dim Shared As Integer maxScr
Dim Shared As String macros (MAX_MACROS, MACRO_SIZE)
Dim Shared As Integer macrosPtr
Dim Shared As Integer debuggingThisShit

' Items
Dim Shared As Integer maxItem
Dim Shared As Integer itemSetx, itemSety, itemSetStep, itemSetOr, itemFlag, slotFlag
Dim Shared As Integer itemSelectClr, itemSelectC1, itemSelectC2, itemEmpty



Sub displayMe (clausula As String)
    Dim i As Integer
    Dim p As String

    For i = 1 To Len (clausula)
        'p = Str (asc (mid (clausula, i, 1)))
        'if Len (p) = 1 Then p = "00" + p
        'If Len (p) = 2 Then p = "0" + p
        '? p;
        ? Hex (asc (mid (clausula, i, 1)), 2);
        If i < Len (clausula) Then ? ", ";
    Next i
    Print
End Sub

Sub resetScript (n as Integer)
    Dim as integer i
    For i = 0 to n
        script (i) = ""
    next i
    For i = 0 to 16383
        myBin (i) = 0
    Next i
End Sub

Sub stringToArray (in As String)
    Dim As Integer m, index, i1, i2, found
    Dim As String character, curWord
    
    For m = 0 To LIST_WORDS_SIZE: lP (m) = "": Next m
    in = Trim (in): If in = "" Then Exit Sub
        
    index = 0: curWord = "": in = in + " "
    
    For m = 1 To Len (in)
        character = Ucase (Mid (in, m, 1))
        If Instr (" " & Chr (9) & ",<;()", character) _
            Or (character = ">" and curWord <> "<") _
            Or (character = "=" and (curWord <> "<" and curWord <> ">" and curWord <> "!")) Then
            If curWord <> "" Then
                ' Macro insertion
                If Left (curWord, 1) = "%" Then
                    ' Attempt to find macro
                    found = 0
                    For i1 = 0 TO MAX_MACROS
                        If curWord = macros (i1, 0) Then
                            For i2 = 1 TO MACRO_SIZE
                                If macros (i1, i2) <> "" Then
                                    lP (index) = macros (i1, i2)            
                                    index = index + 1
                                    IF index >= LIST_WORDS_SIZE Then Exit For
                                End If
                            Next i2
                            found = -1
                            Exit For
                        End If
                    Next i1
                    If Not found Then
                        lP (index) = curWord
                        index = index + 1
                        If index >= LIST_WORDS_SIZE Then Exit For
                    End If
                Else
                    lP (index) = curWord
                    index = index + 1
                    If index >= LIST_WORDS_SIZE Then Exit For
                End If
                curWord = ""
            ElseIf character = ">" Then
                ' Fix <>
                If index > 0 And lP (index - 1) = "<" Then
                    lP (index - 1) = "<>"
                    character = " "
                End If
            End If
            
            If Instr (" " & Chr (9), character) = 0 Then
                lP (index) = character
                index = index + 1
                If index >= LIST_WORDS_SIZE Then Exit For
            End If      
        Else
            curWord = curWord & character
        End If
    Next m
    If debuggingThisShit Then for m = 0 to index:Print lP (m); " ";:next m: Print
End Sub

Function pval (s as string) as integer
    Dim res as integer
    Dim i as integer
    ' Patch
    if s = "SLOT_SELECTED" then
        pval = 128 + slotFlag
    elseif s = "ITEM_SELECTED" then
        pval = 128 + itemFlag
    else
        if (left(s, 1) = "#") Then
            '? "CALL TO GET VALUE OF " & right (s, len(s) - 1)
            res = 128 + pval (right (s, len(s) - 1))
            '? "WHICH WAS " & (res - 128)
        ElseIf (left (s, 1) = "$") Then
            res = -1
            For i = 0 To LIST_ALIAS_SIZE
                '? "[" & s & "] [" & listaAlias (i) & "] (" & i & ")"
                if s = listaAlias (i) Then res = i: Exit For
            Next i
            '? "ALIAS: " & s & " VALUE:" & res
        Else
            res = val (s)
        End If
        pval = res
    end if
end function

Sub ProcesaItems (f As Integer)
    Dim terminado As Integer
    Dim linea As String
    terminado = 0
    While Not terminado
        Line input #f, linea
        linea = Trim (linea, Any chr (32) + chr (9))
        stringToArray (linea)
        Select Case Ucase (lP (0))
            Case "SLOT_FLAG":
                slotFlag = val (lP (1))
            Case "ITEM_FLAG":
                itemFlag = val (lP (1))
            Case "LOCATION":
                itemSetX = val (lP (1))
                itemSetY = val (lP (3))
            Case "DISPOSITION":
                itemSetStep = val (lP (3))
                If lP (1) = "HORZ" then itemSetOr = 0 Else ItemSetOr = 1
            Case "SELECTOR":
                itemSelectClr = val (lP (1))
                itemSelectC1 = val (lP (3))
                itemSelectC2 = val (lP (5))
            Case "EMPTY":
                itemEmpty = val (lP (1))
            Case "SIZE":
                maxItem = val (lP (1))
            Case "END":
                terminado = Not 0
        End Select
        If eof (f) Then terminado = Not 0
    Wend
End Sub

Sub addAlias (nameA As String, flag As Integer)
    listaAlias (flag) = nameA
    '? "Adding " & flag & " = " & nameA
End Sub

Sub AddMacro ()
    ' Macro name is lP (0)
    ' Macro is from lP (1) onwards (MACRO_SIZE words)
    Dim As Integer i
    For i = 0 To MACRO_SIZE
        macros (macrosPtr, i) = lP (i)
    Next i
    If macrosPtr < MAX_MACROS Then macrosPtr = macrosPtr + 1 Else Print "** WARNING ** MAX_MACROS reached! Next will overwrite last."
End Sub

Sub ProcesaAlias (f As Integer)
    Dim terminado As Integer
    Dim linea As String
    terminado = 0
    While Not terminado
        Line input #f, linea
        linea = Trim (linea, Any chr (32) + chr (9))
        stringToArray (linea)
        If lP (0) = "END" Then terminado = Not 0
        If Left (lP (0), 1) = "$" Then
            AddAlias lP (0), pval (lP (1))
        ElseIf Left (lP (0), 1) = "%" Then
            AddMacro
        End If
        If eof (f) Then terminado = Not 0
    Wend
End Sub

Sub autoExpandFlags ()
    Dim As Integer irw
    ' Esta funci?(R) ?uto-expande "#X" por "FLAG X" en el primer par?-?tro
    ' vale para no tener que poner "SET FLAG $HOLA = 1" y poder poner "SET $HOLA = 1"
    ' que me parece un poco menos co???? y, endehe luego, m?? legible.
    
    ' En cualquier caso est? ?n LP 1, y al detectarla hay que echar lo dem?? una casilla "p?????? 
    ' y meter flag en LP 1 y el valor en LP 2.
    
    ' ?Cu?(R)?os echar p'atr??? Pongamos que 10, cubrir? ?sto mucho rato hasta que casque y
    ' yo me tire 2 horas pregunt?(R)?ome por qu?(R)?    
    ' P??? para no variar la CALIDAZZ de este c??(C)?ow.
    
    If Len (lP (1)) > 1 Then
        If Left (lP (1), 1) = "$" Then
            For irw = 10 to 2 Step -1
                lP (irw) = lP (irw - 1)
            Next irw
            lP (1) = "FLAG"
        End If
    End If  
End Sub

Function procesaClausulas (f As integer) As String
    ' Lee cl?u?ulas de la pantalla nPant del archivo abierto f
    Dim linea As String
    Dim sc_terminado As Integer
    Dim estado As integer
    Dim clausulas As String
    Dim clausula As String
    Dim numclausulas As Integer
    Dim longitud As Integer
    Dim ai As Integer
    Dim itt As Integer
    
    Dim As Integer fzx1, fzx2, fzy1, fzy2

    Dim As Integer dF

    sc_terminado = 0
    estado = 0
    numclausulas = 0
    longitud = 0
    clausulas = ""

    '' ===========================================================================
    ' Decorations?
    If doIncludeDecos Then
        ' Abrimos el archivo
        dF = FreeFile
        Open decoInclude For Input as #dF
            ' Buscamos la pantalla en cuesti?(R)??           
            While Not sc_terminado And Not Eof (dF)
                Line input #dF, linea
                linea = Trim (linea, Any chr (32) + chr (9))
                If linea <> "" Then
                    stringToArray (linea)
                    If lP (0) = "ENTERING" and val (lP (2)) = decoFetch Then
                        estado = 1
                        sc_terminado = Not 0
                    End If
                End If
            Wend

            If estado = 1 Then
                ? "Including custom decorations for screen " & decoFetch

                ' Creamos una nueva clausula IF TRUE
                clausula = chr (&HF0)
                clausulasUsed (&HF0) = -1

                ' Then
                clausula = clausula + Chr (255)

                ' Ahora buscamos la secci?(R) ,,ECORATIONS
                sc_terminado = 0
                While Not sc_terminado And Not Eof (dF)
                    Line input #dF, linea
                    linea = Trim (linea, Any chr (32) + chr (9))
                    stringToArray (linea)

                    if lP(0) = "DECORATIONS" Then
                        ' parsear e incluir una lista de prints.
                        clausula = clausula + Chr (&HF4)
                        actionsUsed (&HF4) = -1

                        do
                            Line input #dF, linea
                            linea = Trim (linea, Any chr (32) + chr (9))
                            if ucase (linea)="END" then sc_terminado = -1: exit do
                            stringToArray (linea)
                            ' X,Y,T -> XY T
                            clausula = clausula + Chr ((Val(lP(0)) Shl 4) + (Val(lP(2)) And 15)) + Chr (Val(lP(4)))
                        loop

                        ' END del decorations
                        clausula = clausula + Chr (&HFF)
                    End If
                Wend

                ' End de la cl?u?ula
                clausula = clausula + Chr (&HFF)

                ' A???(C)mos la longitud de la cl?u?ula a la cl?u?ula
                clausula = Chr (len (clausula)) + clausula

                ' Y la cl?u?ula a la lista de cl?u?ulas.
                clausulas = clausulas + clausula
            End If
        Close dF
    End If
    '' ===========================================================================

    clausula = ""
    sc_terminado = 0
    estado = 0

    If f Then
        While not sc_terminado And Not eof (f)
            Line input #f, linea
            linea = Trim (linea, Any chr (32) + chr (9))
            '?estado & " " & linea
            '?linea ;"-";:displayMe clausula
            stringToArray (linea)

            if estado <> 1 then
                ' Leyendo cl?u?ulas
                Select Case lP (0)
                    case "IF":
                        autoExpandFlags ()
                        Select Case lP (1)
                            Case "PLAYER_HAS_ITEM":
                                clausula = clausula + chr (&H1) + chr (pval (lP (2)))
                                numClausulas = numClausulas + 1
                                clausulasUsed (&H1) = -1
                            Case "PLAYER_HASN'T_ITEM":
                                clausula = clausula + chr (&H2) + chr (pval (lP (2)))
                                numClausulas = numClausulas + 1
                                clausulasUsed (&H2) = -1
                            Case "SEL_ITEM":
                                Select case lP (2)
                                    Case "=":
                                        clausula = clausula + chr (&H10) + chr (itemFlag) + chr (pval (lP (3)))
                                        numClausulas = numClausulas + 1
                                        clausulasUsed (&H10) = -1
                                    Case "<>", "!=":
                                        clausula = clausula + chr (&H13) + chr (itemFlag) + chr (pval (lP (3)))
                                        numClausulas = numClausulas + 1
                                        clausulasUsed (&H13) = -1
                                End Select
                            Case "ITEM":
                                Select case lP (3)
                                    Case "=":
                                        clausula = clausula + chr (&H3) + chr (pval (lP (2))) + chr (pval(lP (4)))
                                        numClausulas = numClausulas + 1
                                        clausulasUsed (&H3) = -1
                                    Case "<>", "!=":
                                        clausula = clausula + chr (&H4) + chr (pval (lP (2))) + chr (pval(lP (4)))
                                        numClausulas = numClausulas + 1
                                        clausulasUsed (&H4) = -1
                                End Select
                            Case "FLAG":
                                Select Case lP (3)
                                    Case "=":
                                        if lP (4) = "FLAG" Then
                                            clausula = clausula + chr (&H14) + chr (pval (lP (2))) + chr (pval(lP (5)))
                                            clausulasUsed (&H14) = -1
                                        Else
                                            clausula = clausula + chr (&H10) + chr (pval (lP (2))) + chr (pval(lP (4)))
                                            clausulasUsed (&H10) = -1
                                        End If
                                    Case "<":
                                        If lP (4) = "FLAG" Then
                                            clausula = clausula + chr (&H15) + chr (pval (lP (2))) + chr (pval(lP (5)))
                                            clausulasUsed (&H15) = -1
                                        Else
                                            clausula = clausula + chr (&H11) + chr (pval (lP (2))) + chr (pval(lP (4)))
                                            clausulasUsed (&H11) = -1
                                        End If
                                    Case ">":
                                        If lP (4) = "FLAG" Then
                                            clausula = clausula + chr (&H16) + chr (pval (lP (2))) + chr (pval(lP (5)))
                                            clausulasUsed (&H16) = -1
                                        Else
                                            clausula = clausula + chr (&H12) + chr (pval (lP (2))) + chr (pval(lP (4)))
                                            clausulasUsed (&H12) = -1
                                        End If
                                    Case "<>", "!=":
                                        If lP (4) = "FLAG" Then
                                            clausula = clausula + chr (&H17) + chr (pval (lP (2))) + chr (pval(lP (5)))
                                            clausulasUsed (&H17) = -1
                                        Else
                                            clausula = clausula + chr (&H13) + chr (pval (lP (2))) + chr (pval(lP (4)))
                                            clausulasUsed (&H13) = -1
                                        End If
                                End Select
                                numClausulas = numClausulas + 1
                            Case "PLAYER_TOUCHES":
                                clausula = clausula + chr (&H20) + chr (pval (lP (2))) + chr (pval (lP (4)))
                                clausulasUsed (&H20) = -1
                                numClausulas = numClausulas + 1
                            Case "PLAYER_IN_X":
                                clausula = clausula + chr (&H21) + chr (val (lP (2))) + chr (val (lP (4)))
                                clausulasUsed (&H21) = -1
                                numClausulas = numClausulas + 1
                            Case "PLAYER_IN_X_TILES":
                                fzx1 = val (lP (2)) * 16 - 15
                                If fzx1 < 0 Then fzx1 = 0
                                fzx2 = val (lP (4)) * 16 + 15
                                If fzx2 > 255 Then fzx2 = 255
                                clausula = clausula + chr (&H21) + chr (fzx1) + chr (fzx2)
                                clausulasUsed (&H21) = -1
                                numClausulas = numClausulas + 1
                            Case "PLAYER_IN_Y":
                                clausula = clausula + chr (&H22) + chr (val (lP (2)) * 16 - 15) + chr (val (lP (4)) * 16 + 15)
                                clausulasUsed (&H22) = -1
                                numClausulas = numClausulas + 1
                            Case "PLAYER_IN_Y_TILES":
                                fzx1 = val (lP (2)) * 16 - 15
                                If fzx1 < 0 Then fzx1 = 0
                                fzx2 = val (lP (4)) * 16 + 15
                                If fzx2 > 191 Then fzx2 = 191
                                clausula = clausula + chr (&H22) + chr (fzx1) + chr (fzx2)
                                clausulasUsed (&H22) = -1
                                numClausulas = numClausulas + 1
                            Case "POSSEE":
                                clausula = clausula + Chr (&H23)
                                clausulasUsed (&H23) = -1
                                numClausulas = numClausulas + 1                             
                            Case "ALL_ENEMIES_DEAD"
                                clausula = clausula + chr (&H30)
                                clausulasUsed (&H30) = -1
                                numClausulas = numClausulas + 1
                            Case "ENEMIES_KILLED_EQUALS"
                                clausula = clausula + chr (&H31) + chr (pval (lP (2)))
                                clausulasUsed (&H31) = -1
                                numClausulas = numClausulas + 1
                            Case "PLAYER_HAS_OBJECTS"
                                clausula = clausula + chr (&H40)
                                clausulasUsed (&H40) = -1
                                numClausulas = numClausulas + 1
                            Case "OBJECT_COUNT"
                                clausula = clausula + chr (&H41) + chr (pval (lP (3)))
                                clausulasUsed (&H41) = -1
                                numClausulas = numClausulas + 1
                            Case "NPANT"
                                clausula = clausula + chr (&H50) + chr (pval (lP (2)))
                                clausulasUsed (&H50) = -1
                                numClausulas = numClausulas + 1
                            Case "NPANT_NOT"
                                clausula = clausula + chr (&H51) + chr (pval (lP (2)))
                                clausulasUsed (&H51) = -1
                                numClausulas = numClausulas + 1
                            Case "JUST_PUSHED"
                                clausula = clausula + chr (&H60)
                                clausulasUsed (&H60) = -1
                                numClausulas = numClausulas + 1
                            Case "TIMER"
                                If lP (2) = ">=" Then
                                    clausula = clausula + chr (&H70) + chr (pval (lP (3)))
                                    clausulasUsed (&H70) = -1
                                    numClausulas = numClausulas + 1
                                ElseIf lP (2) = "<=" Then
                                    clausula = clausula + chr (&H71) + chr (pval (lP (3)))
                                    clausulasUsed (&H71) = -1
                                    numClausulas = numClausulas + 1
                                End If
                            Case "LEVEL"
                                If lP (2) = "=" Then
                                    clausula = clausula + Chr (&H80) + chr (pval (lP (3)))
                                    clausulasUsed (&H80) = -1
                                    numClausulas = numClausulas + 1
                                End If
                            Case "TRUE"
                                clausula = clausula + chr (&HF0)
                                clausulasUsed (&HF0) = -1
                                numClausulas = numClausulas + 1
                            Case Else
                                ' Intento recuperar para construcciones tipo IF #3 = 4!
                                '                                            0  1  2 3
                                If lP (1) <> "" Then
                                    If lP (1) = "SLOT_SELECTED" Then lP (1) = "#" & slotFlag
                                    If lP (1) = "ITEM_SELECTED" Then lP (1) = "#" & itemFlag
                                    If Left (lP (1), 1) = "#" Then
                                        ' Generar un IF FLAG n = ...
                                        ' Shift:
                                        For itt = 5 To 3 Step -1
                                            lP (itt) = lP (itt - 1)
                                        Next itt
                                        
                                        lP (2) = Right (lP (1), len (lP (1)) - 1)
                                                        
                                        Select Case lP (3)
                                            Case "=":
                                                if lP (4) = "FLAG" Then
                                                    clausula = clausula + chr (&H14) + chr (pval (lP (2))) + chr (pval(lP (5)))
                                                    clausulasUsed (&H14) = -1
                                                Else
                                                    clausula = clausula + chr (&H10) + chr (pval (lP (2))) + chr (pval(lP (4)))
                                                    clausulasUsed (&H10) = -1
                                                End If
                                            Case "<":
                                                If lP (4) = "FLAG" Then
                                                    clausula = clausula + chr (&H15) + chr (pval (lP (2))) + chr (pval(lP (5)))
                                                    clausulasUsed (&H15) = -1
                                                Else
                                                    clausula = clausula + chr (&H11) + chr (pval (lP (2))) + chr (pval(lP (4)))
                                                    clausulasUsed (&H11) = -1
                                                End If
                                            Case ">":
                                                If lP (4) = "FLAG" Then
                                                    clausula = clausula + chr (&H16) + chr (pval (lP (2))) + chr (pval(lP (5)))
                                                    clausulasUsed (&H16) = -1
                                                Else
                                                    clausula = clausula + chr (&H12) + chr (pval (lP (2))) + chr (pval(lP (4)))
                                                    clausulasUsed (&H12) = -1
                                                End If
                                            Case "<>", "!=":
                                                If lP (4) = "FLAG" Then
                                                    clausula = clausula + chr (&H17) + chr (pval (lP (2))) + chr (pval(lP (5)))
                                                    clausulasUsed (&H17) = -1
                                                Else
                                                    clausula = clausula + chr (&H13) + chr (pval (lP (2))) + chr (pval(lP (4)))
                                                    clausulasUsed (&H13) = -1
                                                End If
                                        End Select
                                        numClausulas = numClausulas + 1
                                    End If
                                End If
                        End Select
                    case "THEN":
                        clausula = clausula + Chr (255)
                        if numclausulas = 0 Then Print "ERROR: THEN sin cl?u?ulas": sc_terminado = -1
                        estado = 1
                    case "END":
                        if estado = 0 then
                        sc_terminado = -1
                        end if
                end select
            else
                ' Leyendo acciones
                Select Case lP (0)
                    Case "SET":
                        autoExpandFlags ()
                        Select Case lP (1)
                            Case "ITEM":
                                clausula = clausula + Chr (&H0) + Chr (pval (lP (2))) + chr (pval (lP (4)))
                                actionsUsed (&H0) = -1
                            Case "FLAG":
                                clausula = clausula + Chr (&H1) + Chr (pval (lP (2))) + chr (pval (lP (4)))
                                actionsUsed (&H1) = -1
                            Case "TILE":
                                clausula = clausula + Chr (&H20) + Chr (pval (lP (3))) + Chr (pval (lP (5))) + Chr (pval (lP (8)))
                                actionsUsed (&H20) = -1
                            Case "SAFE":
                                If lp (2) = "HERE" Then
                                    clausula = clausula + Chr (&HEA)
                                    actionsUsed (&HEA) = -1
                                Else
                                    clausula = clausula + Chr (&HE9) + Chr (pval (lP (2))) + Chr (pval (lp (4))) + Chr (pval (lp (6)))
                                    actionsUsed (&HE9) = -1
                                End If
                            Case "BEH":
                                clausula = clausula + Chr (&H21) + Chr (pval (lP (3))) + Chr (pval (lP (5))) + Chr (pval (lP (8)))
                                actionsUsed (&H21) = -1                                 
                        End Select
                    Case "INC":
                        autoExpandFlags ()
                        Select Case lP (1)
                            Case "FLAG":
                                clausula = clausula + Chr (&H10) + Chr (pval (lP (2))) + chr (pval (lP (4)))
                                actionsUsed (&H10) = -1
                            Case "LIFE":
                                clausula = clausula + Chr (&H30) + Chr (pval (lP (2)))
                                actionsUsed (&H30) = -1
                            Case "OBJECTS":
                                clausula = clausula + Chr (&H40) + Chr (pval (lP (2)))
                                actionsUsed (&H40) = -1
                        End Select
                    Case "DEC":
                        autoExpandFlags ()
                        Select Case lP (1)
                            Case "FLAG":
                                clausula = clausula + Chr (&H11) + Chr (pval (lP (2))) + chr (pval (lP (4)))
                                actionsUsed (&H11) = -1
                            Case "LIFE":
                                clausula = clausula + Chr (&H31) + Chr (pval (lP (2)))
                                actionsUsed (&H31) = -1
                            Case "OBJECTS":
                                clausula = clausula + Chr (&H41) + Chr (pval (lP (2)))
                                actionsUsed (&H41) = -1
                        End Select
                    Case "ADD":
                        clausula = clausula + Chr (&H12) + Chr (pval (lP (2))) + chr (pval (lP (4)))
                        actionsUsed (&H12) = -1
                    Case "SUB":
                        clausula = clausula + Chr (&H13) + Chr (pval (lP (2))) + chr (pval (lP (4)))
                        actionsUsed (&H13) = -1
                    Case "SWAP":
                        clausula = clausula + Chr (&H14) + Chr (pval (lP (1))) + chr (pval (lP (3)))
                        actionsUsed (&H14) = -1
                    Case "FLIPFLOP":
                        clausula = clausula + Chr (&H15) + Chr (pval (lP (1)))
                        actionsUsed (&H15) = -1
                    Case "FLICKER":
                        clausula = clausula + Chr (&H32)
                        actionsUsed (&H32) = -1
                    Case "DIZZY":
                        clausula = clausula + Chr (&H33)
                        actionsUsed (&H33) = -1
                    Case "PRINT_TILE_AT":
                        clausula = clausula + Chr (&H50) + Chr (pval (lP (2))) + Chr (pval (lP (4))) + Chr (pval (lP (7)))
                        actionsUsed (&H50) = -1
                    Case "SET_FIRE_ZONE":
                        clausula = clausula + Chr (&H51) + Chr (pval (lP (1))) + Chr (pval (lP (3))) + Chr (pval (lP (5))) + Chr (pval (lP (7)))
                        actionsUsed (&H51) = -1
                    Case "SET_FIRE_ZONE_TILES":
                        fzx1 = pval (lP (1)) * 16 - 15
                        If fzx1 < 0 Then fzx1 = 0
                        fzy1 = pval (lP (3)) * 16 - 15
                        If fzy1 < 0 Then fzy1 = 0
                        fzx2 = pval (lP (5)) * 16 + 15
                        If fzx2 > 254 Then fzx2 = 254
                        fzy2 = pval (lP (7)) * 16 + 15
                        If fzy2 > 175 Then fzy2 = 175
                        
                        clausula = clausula + Chr (&H51) + Chr (fzx1) + Chr (fzy1) + Chr (fzx2) + Chr (fzy2)
                        actionsUsed (&H51) = -1
                    Case "INVALIDATE":
                        clausula = clausula + Chr (&H52)
                        actionsUsed (&H52) = -1
                    Case "SHOW_COINS":
                        clausula = clausula + Chr (&H60)
                        actionsUsed (&H60) = -1
                    Case "HIDE_COINS":
                        clausula = clausula + Chr (&H61)
                        actionsUsed (&H61) = -1
                    Case "ENABLE_KILL_SLOWLY"
                        clausula = clausula + Chr (&H62)
                        actionsUsed (&H62) = -1
                    Case "DISABLE_KILL_SLOWLY"
                        clausula = clausula + Chr (&H63)
                        actionsUsed (&H63) = -1
                    Case "ENABLE_TYPE_6"
                        clausula = clausula + Chr (&H64)
                        actionsUsed (&H64) = -1
                    Case "DISABLE_TYPE_6"
                        clausula = clausula + Chr (&H65)
                        actionsUsed (&H65) = -1
                    Case "ENABLE_MAKE_TYPE_6"
                        clausula = clausula + Chr (&H66)
                        actionsUsed (&H66) = -1
                    Case "DISABLE_MAKE_TYPE_6"
                        clausula = clausula + Chr (&H67)
                        actionsUsed (&H67) = -1
                    Case "REDRAW"
                        clausula = clausula + Chr (&H6E)
                        actionsUsed (&H6E) = -1
                    Case "REENTER"
                        clausula = clausula + Chr (&H6F)
                        actionsUsed (&H6F) = -1
                    Case "REHASH"
                        clausula = clausula + Chr (&H73)
                        actionsUsed (&H73) = -1
                    Case "WARP_TO"
                        clausula = clausula + Chr (&H6D) + Chr (pval (lP (1))) + Chr (pval (lP (3))) + Chr (pval (lP (5)))
                        actionsUsed (&H6D) = -1
                    Case "REPOSTN"
                        clausula = clausula + Chr (&H6C) + Chr (pval (lP (1))) + Chr (pval (lP (3)))
                        actionsUsed (&H6C) = -1
                    Case "SETX"
                        clausula = clausula + Chr (&H6B) + Chr (pval (lP (1)))
                        actionsUsed (&H6B) = -1
                    Case "SETY"
                        clausula = clausula + Chr (&H6A) + Chr (pval (lP (1)))
                        actionsUsed (&H6A) = -1
                    Case "SETXY"
                        clausula = clausula + Chr (&H68) + Chr (pval (lP (1))) + Chr (pval (lP (3)))
                        actionsUsed (&H68) = -1
                    Case "WARP_TO_LEVEL"
                        clausula = clausula + Chr (&H69) + Chr (pval (lP (1))) + Chr (pval (lP (3))) + Chr (pval (lP (5))) + Chr (pval (lP (7))) + Chr (pval (lP (9)))
                        actionsUsed (&H69) = -1
                    Case "SET_TIMER"
                        clausula = clausula + Chr (&H70) + Chr (pval (lP (1))) + Chr (pval (lP (3)))
                        actionsUsed (&H70) = -1
                    Case "TIMER_START"
                        clausula = clausula + Chr (&H71)
                        actionsUsed (&H71) = -1
                    Case "TIMER_STOP"
                        clausula = clausula + Chr (&H72)
                        actionsUsed (&H72) = -1
                    Case "ENEMY"
                        If lP (2) = "ON" Then
                            clausula = clausula + Chr (&H80) + Chr (pval (lP (1)))
                            actionsUsed (&H80) = -1
                        ElseIf lP (2) = "OFF" Then
                            clausula = clausula + Chr (&H81) + Chr (pval (lP (1)))
                            actionsUsed (&H81) = -1
                        ElseIf lp (2) = "TYPE" Then
                            clausula = clausula + Chr (&H83) + Chr (pval (lP (1))) + Chr (pval (lP (3)))
                            actionsUsed (&H83) = -1
                        End If
                    Case "ENEMIES"
                        If lp (1) = "RESTORE" Then
                            If lp (2) = "ALL" Then
                                clausula = clausula + Chr (&H85)
                                actionsUsed (&H85) = -1
                            Else
                                clausula = clausula + Chr (&H84)
                                actionsUsed (&H84) = -1
                            End If
                        End If
                    Case "ADD_FLOATING_OBJECT"
                        clausula = clausula + Chr (&H82) + Chr (pval (lP (1))) + Chr (pval (lP (3))) + Chr (pval (lP (5)))
                        actionsUsed (&H82) = -1
                    Case "ADD_CONTAINER"
                        clausula = clausula + Chr (&H82) + Chr (128 + pval (lP (1))) + Chr (pval (lP (3))) + Chr (pval (lP (5)))
                        actionsUsed (&H82) = -1
                    Case "NEXT_LEVEL":
                        clausula = clausula + Chr (&HD0)
                        actionsUsed (&HD0) = -1
                    Case "SOUND":
                        clausula = clausula + Chr (&HE0) + Chr (pval (lP (1)))
                        actionsUsed (&HE0) = -1
                    Case "SHOW":
                        clausula = clausula + Chr (&HE1)
                        actionsUsed (&HE1) = -1
                    Case "RECHARGE":
                        clausula = clausula + Chr (&HE2)
                        actionsUsed (&HE2) = -1
                    Case "TEXT":
                        clausula = clausula + Chr (&HE3)
                        for ai = 1 To Len (lP (1))
                            if ai = 31 Then Exit For
                            If Mid (lP (1), ai, 1) = "_" Then
                                clausula = clausula + Chr (0)
                            Else
                                clausula = clausula + Chr (Asc(Mid (lP (1), ai, 1)) - 32)
                            End If
                        Next ai
                        clausula = clausula + Chr (&HEE)
                        actionsUsed (&HE3) = -1
                    Case "EXTERN":
                        clausula = clausula + Chr (&HE4) + Chr (Val (lP (1)))
                        actionsUsed (&HE4) = -1
                    Case "EXTERN_E":
                        clausula = clausula + Chr (&HE8) + Chr (Val (lP (1))) + Chr (Val (lP (3)))
                        actionsUsed (&HE8) = -1
                    Case "PAUSE":
                        clausula = clausula + Chr (&HE5) + Chr (Pval (lP (1)))
                        actionsUsed (&HE5) = -1
                    Case "MUSIC"
                        If lP (1) = "OFF" Then
                            clausula = clausula + Chr (&HE6) + Chr (&HFF)
                        Else
                            clausula = clausula + Chr (&HE6) + Chr (Pval (lP (1)))
                        End If
                        actionsUsed (&HE6) = -1
                    Case "REDRAW_ITEMS"
                        clausula = clausula + Chr (&HE7)
                        actionsUsed (&HE7) = -1
                    Case "GAME":
                        clausula = clausula + Chr (&HF0)
                        actionsUsed (240) = -1
                    Case "WIN":
                        clausula = clausula + Chr (&HF1)
                        actionsUsed (241) = -1
                    Case "BREAK":
                        clausula = clausula + Chr (&HF2)
                        actionsUsed (&HF2) = -1
                    Case "GAME_ENDING":
                        clausula = clausula + Chr (&HF3)
                        actionsUsed (&HF3) = -1
                    case "DECORATIONS"
                        ' parsear e incluir una lista de prints.
                        clausula = clausula + Chr (&HF4)
                        actionsUsed (&HF4) = -1
                        do
                            Line input #f, linea
                            linea = Trim (linea, Any chr (32) + chr (9))
                            if ucase (linea)="END" then exit do
                            stringToArray (linea)
                            ' X,Y,T -> XY T
                            clausula = clausula + Chr ((Val(lP(0)) Shl 4) + (Val(lP(2)) And 15)) + Chr (Val(lP(4)))
                        loop
                        clausula = clausula + Chr (&HFF)
                    Case "END":
                        clausula = clausula + Chr (&HFF)
                        clausula = Chr (len (clausula)) + clausula
                        clausulas = clausulas + clausula
                        numclausulas = 0
                        estado = 0
                        If debuggingThisShit Then 
                            displayMe clausula
                        End If
                        clausula = ""
                End Select
            End if
        Wend
    End If
    
    If Clausulas <> "" Then procesaClausulas = Clausulas + Chr (255)
End Function


Declare Sub writeInterpreter (fName As String)
Dim Shared As Integer errorsV5
Dim Shared As Integer fI

Function compile (inName As String, nRooms As Integer, rampageIn As Integer) As Integer
	Dim As Integer f, f2, f3, i, j, clin, nPant, maxidx, scriptCount, binPt, offsPt
		debuggingThisShit = 0'-1
		maxClausuleSize = 0
		itemEmpty = -1
	Dim As String linea, clausulas, o, inFileName, outFileName
	Dim As Integer keepGoing, sDone, nSections, killing
	Dim As String thisLevelConstantName

	' TODO: Comprobaci?(R) ?e la entrada
	'inFileName = "test.spt"
	'outFileName = "msc.h"
	inFileName = inName
	maxidx = 2 * nRooms
	maxScr = nRooms - 1
	rampage = rampageIn

	If inName = "" Or maxidx = 0 Then Print "**ERROR** v=5.X needs in= and rooms=": Return 1

	redim script (maxidx + 5)
	redim addresses (maxidx + 5)
	resetScript (maxidx + 5)

	Kill "scripts.bin"

	macrosPtr = 0
	For i = 0 To MAX_MACROS
	    For j = 0 TO MACRO_SIZE
	        macros (i, j) = ""
	    Next j
	Next i

	f = Freefile
	Open inFileName for input as #f
	f2 = Freefile
	Open "scripts.bin" For Binary as #f2
	f3 = Freefile
	Open "msc-config.h" For Output as #f3

	Print #f3, "// msc-config.h"
	Print #f3, "// Generated by Mojon Script Compiler v3.98 20220304 from MT Engine MK1 v5.10+"
	Print #f3, "// Copyleft 2014, 2019, 2022 The Mojon Twins"
	Print #f3, ""
	Print #f3, "unsigned char sc_x, sc_y, sc_n, sc_m, sc_c;"
	Print #f3, "unsigned char script_result = 0;"
	Print #f3, "unsigned char sc_terminado = 0;"
	Print #f3, "unsigned char sc_continuar = 0;"
	Print #f3, "unsigned int main_script_offset;"

	If Not rampage Then
	    Print #f3, "extern unsigned char main_script [0];"
	    Print #f3, "#asm"
	    Print #f3, "    ._main_script"
	    Print #f3, "        BINARY ""scripts.bin"""
	    Print #f3, "#endasm"
	End If

	Print #f3, "unsigned char warp_to_level;"
	Print #f3, "extern unsigned char *script;"
	Print #f3, "#asm"
	Print #f3, "    ._script defw 0"
	Print #f3, "#endasm"
	Print #f3, ""

	maxClausuleSize = 0
	scriptCount = 0
	offsPt = 0
	nSections = 0
	killing = 0

	Print "Parsing " & inFileName
	Print

	keepGoing = -1
	sDone = 0
	decoInclude = ""
	thisLevelConstantName = ""
	While keepGoing
	    if (eof (f)) then
	        keepGoing = 0
	        linea = ""
	        'if sDone then
	            lP (0) = "END_OF_LEVEL"
	            killing = -1
	        'end if
	    else
	        Line input #f, linea
	        linea = Trim (linea, Any chr (32) + chr (9))
	        stringToArray (linea)
	    end if

	    doIncludeDecos = 0

	    Select Case lP (0)
	        Case "LEVELID":
	            thisLevelConstantName = lP (1)
	            ? "Level " & scriptcount & "'s name is " & thisLevelConstantName
	        Case "INC_DECORATIONS":
	            decoInclude = lP (1)
	            ? "Extra decorations file for current level is " & decoInclude
	            For i = 0 To maxScr: decorated (i) = 0: Next i
	        Case "ITEMSET":
	            procesaItems f
	        Case "DEFALIAS"
	            procesaAlias f
	        Case "ENTERING":
	            sDone = -1
	            if lP (1) <> "GAME" And lp (1) <> "ANY" And decoInclude <> "" Then
	                doIncludeDecos = -1
	                decoFetch = Val (lP (2))
	                decorated (decoFetch) = -1
	            End If
	            clausulas = procesaClausulas (f)
	            stringToArray (linea)
	            if lP (1) = "GAME" then
	                script (maxidx) = clausulas
	            elseif lP (1) = "ANY" then
	                script (maxidx + 1) = clausulas
	            else
	                For i = 2 to LIST_WORDS_SIZE
	                    If lP (i) <> "" And lP (i) <> "," Then
	                        script (2 * val(lP(i))) = clausulas
	                    End If
	                Next i
	            endif
	            nSections = nSections + 1
	        Case "PRESS_FIRE":
	            sDone = -1
	            clausulas = procesaClausulas (f)
	            stringToArray (linea)
	            if lP (2) = "ANY" then
	                script (maxidx + 2) = clausulas
	            else
	                For i = 3 to LIST_WORDS_SIZE
	                    If lP (i) <> "" And lP (i) <> "," Then
	                        script (1 + 2 * val(lP(i))) = clausulas
	                    End If
	                Next i
	            end if
	            nSections = nSections + 1
	        Case "ON_TIMER_OFF":
	            sDone = -1
	            clausulas = procesaClausulas (f)
	            stringToArray (linea)
	            script (maxidx + 3) = clausulas
	            nSections = nSections + 1
	        Case "PLAYER_GETS_COIN":
	            sDone = -1
	            clausulas = procesaClausulas (f)
	            stringToArray (linea)
	            script (maxidx + 4) = clausulas
	            nSections = nSections + 1
	        Case "PLAYER_KILLS_ENEMY":
	            sDone = -1
	            clausulas = procesaClausulas (f)
	            stringToArray (linea)
	            script (maxidx + 5) = clausulas
	            nSections = nSections + 1
	        Case "END_OF_LEVEL":
	            ' Decorations: check if screens containing to ENTERING script
	            ' Should be decorated...
	            If decoInclude <> "" Then
	                For i = 0 To maxScr
	                    If Not decorated (i) Then
	                        doIncludeDecos = -1
	                        decoFetch = i
	                        clausulas = procesaClausulas (0)
	                        script (2 * i) = clausulas
	                        nSections = nSections + 1
	                    End If
	                Next i
	            End If

	            If killing Then
	                Print "End Of Script reached."
	                If nSections Then Print "Sections for the game: " & nSections
	            Else
	                Print "End Of Level reached."
	                Print "Sections in this level: " & nSections
	            End If
	            Print

	            If sDone Then
	                ' write and reset
	                binPt = (maxidx + 6) * 2
	                for i = 0 to maxidx + 5
	                    If Len (script (i)) > maxClausuleSize Then maxClausuleSize = Len (script (i))
	                    If Len (script (i)) = 0 Then
	                        addresses (i) = 0
	                    Else
	                        addresses (i) = binPt
	                    End If
	                    For j = 1 To Len (script (i))
	                        myBin (binPt) = Asc (Mid (script (i), j, 1))
	                        binPt = binPt + 1
	                    Next j
	                    myBin (i * 2) = addresses (i) And 255
	                    myBin (i * 2 + 1) = addresses (i) Shr 8
	                next i
	                For i = 0 To binPt - 1
	                    Put #f2, , myBin (i)
	                Next i

	                If thisLevelConstantName = "" Then
	                    Print #f3, "#define SCRIPT_" & scriptcount & " 0x" & Hex (offsPt, 4)
	                Else
	                    Print #f3, "#define " & thisLevelConstantName & " 0x" & Hex (offsPt, 4)
	                End If

	                offsPt = offsPt + binPt

	                scriptCount = scriptCount + 1
	                resetScript (maxidx + 5)
	            EndIf               
	            sDone = 0
	            decoInclude = ""
	            thisLevelConstantName = ""
	            nSections = 0
	    End Select
	Wend

	If maxItem > 0 then

	    print #f3, ""
	    print #f3, "// This game uses items..."
	    print #f3, ""
	    print #f3, "#define MSC_MAXITEMS " & str (maxitem)
	    print #f3, "#define FLAG_SLOT_SELECTED " & slotFlag
	    print #f3, "#define FLAG_ITEM_SELECTED " & itemFlag
	    print #f3, "#define ITEM_EMPTY " & itemEmpty
	    print #f3, " "
	    print #f3, "unsigned char items [MSC_MAXITEMS];"
	    print #f3, "unsigned char its_it, its_p;"
	    print #f3, " "
	    print #f3, "unsigned char key_z_pressed = 0;"
	    print #f3, " "
    
	    print #f3, "void draw_cursor (unsigned char a, unsigned char b, unsigned char x, unsigned char y) {"
	    print #f3, "    if (a != b) {"
	    print #f3, "        print_at_inv (y, x, 0, 0);"
	    print #f3, "        print_at_inv (y, x + 1, 0, 0);"
	    print #f3, "    } else {"
	    print #f3, "        print_at_inv (y, x, " & itemSelectClr & ", " & itemSelectC1 & ");"
	    print #f3, "        print_at_inv (y, x + 1, " & itemSelectClr & ", " & itemSelectC2 & ");"
	    print #f3, "    }"
	    print #f3, "}"
	    print #f3, " "
    
	    ' Generate display_items
	    If itemSetOr = 0 Then
	        ' Horizontal
	        print #f3, "void display_items (void) {"
	        print #f3, "    its_p = " & itemSetX & ";"
	        print #f3, "    for (its_it = 0; its_it < MSC_MAXITEMS; its_it ++) {"
	        if itemEmpty <> -1 then
	            Print #f3, "        _x = its_p; _y = " & itemSetY & ";"
	            print #f3, "        if (items [its_it]) {"
	            print #f3, "            _t = items [its_it];"
	            print #f3, "        } else {"
	            print #f3, "            _t = " & itemEmpty & ";"
	            print #f3, "        }"
	        else
	            print #f3, "        _x = its_p; _y = " & itemSetY & "; _t = items [its_it]);"           
	        end if
	        print #f3, "        draw_coloured_tile ();"
	        print #f3, "        draw_cursor (its_it, flags [FLAG_SLOT_SELECTED], its_p, " & (itemSetY + 2) & ");"
	        print #f3, "        its_p += " & itemSetStep & ";"
	        print #f3, "    }"
	        print #f3, "}"
	        print #f3, " "
	    Else
	        ' Vertical
	        print #f3, "void display_items (void) {"
	        print #f3, "    its_p = " & itemSetY & ";"
	        print #f3, "    for (its_it = 0; its_it < MSC_MAXITEMS; its_it ++) {"
	        if itemEmpty <> -1 then
	            print #f3, "        if (items [its_it]) {"
	            print #f3, "            _x = " & itemSetX & "; _y = its_p; _t = items [its_it]; "
	            print #f3, "        } else {"
	            print #f3, "            _x = " & itemSetX & "; _y = its_p; _t = " & itemEmpty & ";"
	            print #f3, "        }"
	            print #f3, "        "
	        else
	            print #f3, "        _x = " & itemSetX & "; _y = its_p; _t = items [its_it];"
	        end if
	        print #f3, "        draw_coloured_tile ();"
	        print #f3, "        draw_cursor (its_it, flags [FLAG_SLOT_SELECTED], " & itemSetX & ", its_p + 2);"
	        print #f3, "        its_p += " & itemSetStep & ";"
	        print #f3, "    }"
	        print #f3, "}"
	        print #f3, " "
	    End If
    
	    print #f3, "void do_inventory_fiddling (void) {"
	    print #f3, "    if (key_pressed (KEY_ITEM)) {"
	    print #f3, "        if (!key_z_pressed) {"
	    print #f3, "            PLAY_SOUND (SFX_ITEM_SELECT);"
	    print #f3, "#ifdef MSC_MAXITEMS"
	    print #f3, "            flags [FLAG_SLOT_SELECTED] = (flags [FLAG_SLOT_SELECTED] + 1) % MSC_MAXITEMS;"
	    print #f3, "#else"
	    print #f3, "            flags [FLAG_SLOT_SELECTED] = (flags [FLAG_SLOT_SELECTED] + 1) % SIM_DISPLAY_MAXITEMS;"
	    print #f3, "#endif"
	    print #f3, "            display_items ();"
	    print #f3, "        }"
	    print #f3, "        key_z_pressed = 1;"
	    print #f3, "    } else {"
	    print #f3, "        key_z_pressed = 0;"
	    print #f3, "    }"
	    print #f3, "}"
	    print #f3, " "

	    If clausulasUsed (&H1) Or clausulasUsed (&H2) Then
	        ' Search item
	        print #f3, "unsigned char search_item (unsigned char t) {"
	        print #f3, "    for (its_it = 0; its_it < MSC_MAXITEMS; its_it ++) {"
	        print #f3, "        if (items [its_it] == t) return 1;"
	        print #f3, "    }"
	        print #f3, "    return 0;"
	        print #f3, "}"
	    End If

	    print #f3, ""
	end if

	Close #f, #f2, #f3
	Print "Scripts for " & scriptCount & " levels read and compiled into scripts.bin"
	writeInterpreter "msc.h"
	Return errorsV5
End Function

' ============================================================================
' msc.h: the interpreter, in assembly. run_script (n) runs section n (2n
' ENTERING SCREEN n, 2n + 1 PRESS_FIRE AT SCREEN n, then from 2 * screens:
' ENTERING GAME, ENTERING ANY, PRESS_FIRE AT ANY, ON_TIMER_OFF,
' PLAYER_GETS_COIN, PLAYER_KILLS_ENEMY), as msc3_mk1's C one did. Only the
' conditions and commands the scripts use get code.
' ============================================================================


' A line of assembly: labels (.name) one tab in, the rest two; | separates lines
Sub W (s As String)
	Dim As Integer p
	Dim As String l
	s = s & "|"
	Do
		p = Instr (s, "|")
		If p = 0 Then Exit Do
		l = Left (s, p - 1): s = Mid (s, p + 1)
		If Left (l, 1) = "." Then
			Print #fI, Chr (9) & l
		ElseIf Left (l, 1) = "#" Then
			Print #fI, Chr (9) & l
		ElseIf l = "" Then
			Print #fI, ""
		Else
			Print #fI, Chr (9) & Chr (9) & l
		End If
	Loop While Len (s)
End Sub

' C, as it is
Sub C (s As String)
	Print #fI, s
End Sub

Sub notInV5 (what As String)
	Print "**ERROR** " & what & " is not available in MTE MK1 v5"
	errorsV5 = errorsV5 + 1
End Sub

Sub writeInterpreter (fName As String)
	Dim As Integer i

	' What MK1 v5 doesn't have (msc3_mk1 writes it, but it doesn't compile)
	If actionsUsed (&H33) Then notInV5 "DIZZY"
	For i = &H60 To &H67
		If actionsUsed (i) Then notInV5 "SHOW_COINS, HIDE_COINS, ENABLE/DISABLE_KILL_SLOWLY, ENABLE/DISABLE_(MAKE_)TYPE_6"
	Next i
	If actionsUsed (&H6C) Then notInV5 "REPOSTN"
	If actionsUsed (&H73) Then notInV5 "REHASH"
	If actionsUsed (&H82) Then notInV5 "ADD_FLOATING_OBJECT / ADD_CONTAINER"
	If actionsUsed (&H84) Or actionsUsed (&H85) Then notInV5 "ENEMIES RESTORE"
	If actionsUsed (&HD0) Then notInV5 "NEXT_LEVEL"
	If actionsUsed (&HE9) Or actionsUsed (&HEA) Then notInV5 "SET SAFE"

	fI = FreeFile
	Open fName For Output As #fI

	C "// msc.h - The interpreter of the scripts, for MTE MK1 v5 (La Churrera)"
	C "// Made by msc4 (v=5.X) from the script: do not edit, it is rewritten on every"
	C "// build. The scripts are in scripts.bin (msc-config.h)."
	C ""
	C "#ifdef CLEAR_FLAGS"
	C "	void msc_init_all (void) {"
	If maxItem > 0 Then
		C "		for (sc_c = 0; sc_c < MSC_MAXITEMS; ++ sc_c) {"
		C "			items [sc_c] = 0;"
		C "		}"
		C ""
	End If
	C "		for (sc_c = 0; sc_c < MAX_FLAGS; ++ sc_c) {"
	C "			flags [sc_c] = 0;"
	C "		}"
	C "	}"
	C "#endif"
	C ""
	C "// run_script (n): runs section n of the scripts of the level"
	C "void run_script (unsigned char whichs) {"
	C "	#asm"
	W "ld  hl, 2|add hl, sp|ld  a, (hl)				; A = whichs"
	W ".msc_run"
	W "; The section: main_script_offset + index [whichs] (0: none)"
	W "ld  l, a|ld  h, 0|add hl, hl|ld  de, (_main_script_offset)|add hl, de"
	If rampage Then W "di|push hl|ld  b, SCRIPT_PAGE|call SetRAMBank|pop hl"
	W "ld  e, (hl)|inc hl|ld  d, (hl)"
	If rampage Then W "ld  b, 0|call SetRAMBank|ei"
	W "ld  a, d|or  e|ret z|ld  hl, (_main_script_offset)|add hl, de|ld  (_script), hl"
	If maxItem > 0 Then
		W "; flags [FLAG_ITEM_SELECTED] = items [flags [FLAG_SLOT_SELECTED]]"
		W "ld  a, (_flags + FLAG_SLOT_SELECTED)|ld  e, a|ld  d, 0|ld  hl, _items|add hl, de|ld  a, (hl)|ld  (_flags + FLAG_ITEM_SELECTED), a"
	End If
	W ""
	W ".msc_clause"
	W "; A clause: its length (0xFF ends the section), conditions, 0xFF, actions, 0xFF"
	W "call msc_read_byte|cp  0xFF|ret z|ld  e, a|ld  d, 0|ld  hl, (_script)|add hl, de|ld  (msc_next), hl"
	W ""
	W ".msc_cond"
	W "call msc_read_byte|cp  0xFF|jp  z, msc_actions"
	If clausulasUsed (&H01) Then W "; IF PLAYER_HAS_ITEM n|cp  0x01|jr  nz, msc_c01|call msc_read_vbyte|call msc_search|jp  nz, msc_skip|jp  msc_cond|.msc_c01"
	If clausulasUsed (&H02) Then W "; IF PLAYER_HASNT_ITEM n|cp  0x02|jr  nz, msc_c02|call msc_read_vbyte|call msc_search|jp  z, msc_skip|jp  msc_cond|.msc_c02"
	If clausulasUsed (&H03) Then W "; IF ITEM x = n|cp  0x03|jr  nz, msc_c03|call msc_item_n|jp  nz, msc_skip|jp  msc_cond|.msc_c03"
	If clausulasUsed (&H04) Then W "; IF ITEM x <> n|cp  0x04|jr  nz, msc_c04|call msc_item_n|jp  z, msc_skip|jp  msc_cond|.msc_c04"
	If clausulasUsed (&H10) Then W "; IF FLAG x = n|cp  0x10|jr  nz, msc_c10|call msc_flag_n|jp  nz, msc_skip|jp  msc_cond|.msc_c10"
	If clausulasUsed (&H11) Then W "; IF FLAG x < n|cp  0x11|jr  nz, msc_c11|call msc_flag_n|jp  nc, msc_skip|jp  msc_cond|.msc_c11"
	If clausulasUsed (&H12) Then W "; IF FLAG x > n|cp  0x12|jr  nz, msc_c12|call msc_flag_n|jp  z, msc_skip|jp  c, msc_skip|jp  msc_cond|.msc_c12"
	If clausulasUsed (&H13) Then W "; IF FLAG x <> n|cp  0x13|jr  nz, msc_c13|call msc_flag_n|jp  z, msc_skip|jp  msc_cond|.msc_c13"
	If clausulasUsed (&H14) Then W "; IF FLAG x = FLAG y|cp  0x14|jr  nz, msc_c14|call msc_flag_flag|jp  nz, msc_skip|jp  msc_cond|.msc_c14"
	If clausulasUsed (&H15) Then W "; IF FLAG x < FLAG y|cp  0x15|jr  nz, msc_c15|call msc_flag_flag|jp  nc, msc_skip|jp  msc_cond|.msc_c15"
	If clausulasUsed (&H16) Then W "; IF FLAG x > FLAG y|cp  0x16|jr  nz, msc_c16|call msc_flag_flag|jp  z, msc_skip|jp  c, msc_skip|jp  msc_cond|.msc_c16"
	If clausulasUsed (&H17) Then W "; IF FLAG x <> FLAG y|cp  0x17|jr  nz, msc_c17|call msc_flag_flag|jp  z, msc_skip|jp  msc_cond|.msc_c17"
	If clausulasUsed (&H20) Then
		W "; IF PLAYER_TOUCHES x, y: the player within 15 pixels of the tile|cp  0x20|jr  nz, msc_c20"
		W "call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld  c, a|ld  a, (_gpx)|call msc_near|jp  nc, msc_skip"
		W "call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld  c, a|ld  a, (_gpy)|call msc_near|jp  nc, msc_skip|jp  msc_cond|.msc_c20"
	End If
	If clausulasUsed (&H21) Then W "; IF PLAYER_IN_X x1, x2 (pixels)|cp  0x21|jr  nz, msc_c21|ld  a, (_gpx)|call msc_in|jp  nc, msc_skip|jp  msc_cond|.msc_c21"
	If clausulasUsed (&H22) Then W "; IF PLAYER_IN_Y y1, y2 (pixels)|cp  0x22|jr  nz, msc_c22|ld  a, (_gpy)|call msc_in|jp  nc, msc_skip|jp  msc_cond|.msc_c22"
	If clausulasUsed (&H23) Then W "; IF POSSEE|cp  0x23|jr  nz, msc_c23|ld  a, (_possee)|or  a|jp  z, msc_skip|jp  msc_cond|.msc_c23"
	If clausulasUsed (&H30) Then W "; IF ALL_ENEMIES_DEAD|cp  0x30|jr  nz, msc_c30|ld  a, (_p_killed)|cp  0 + BADDIES_COUNT|jp  nz, msc_skip|jp  msc_cond|.msc_c30"
	If clausulasUsed (&H31) Then W "; IF ENEMIES_KILLED_EQUALS n|cp  0x31|jr  nz, msc_c31|call msc_read_vbyte|ld  hl, _p_killed|cp  (hl)|jp  nz, msc_skip|jp  msc_cond|.msc_c31"
	If clausulasUsed (&H40) Then W "; IF PLAYER_HAS_OBJECTS|cp  0x40|jr  nz, msc_c40|ld  a, (_p_objs)|or  a|jp  z, msc_skip|jp  msc_cond|.msc_c40"
	If clausulasUsed (&H41) Then W "; IF OBJECT_COUNT = n|cp  0x41|jr  nz, msc_c41|call msc_read_vbyte|ld  hl, _p_objs|cp  (hl)|jp  nz, msc_skip|jp  msc_cond|.msc_c41"
	If clausulasUsed (&H50) Then W "; IF NPANT n|cp  0x50|jr  nz, msc_c50|call msc_read_vbyte|ld  hl, _n_pant|cp  (hl)|jp  nz, msc_skip|jp  msc_cond|.msc_c50"
	If clausulasUsed (&H51) Then W "; IF NPANT_NOT n|cp  0x51|jr  nz, msc_c51|call msc_read_vbyte|ld  hl, _n_pant|cp  (hl)|jp  z, msc_skip|jp  msc_cond|.msc_c51"
	If clausulasUsed (&H60) Then W "; IF JUST_PUSHED|cp  0x60|jr  nz, msc_c60|ld  a, (_just_pushed)|or  a|jp  z, msc_skip|jp  msc_cond|.msc_c60"
	If clausulasUsed (&H70) Then W "; IF TIMER >= n|cp  0x70|jr  nz, msc_c70|call msc_read_vbyte|ld  c, a|ld  a, (_timer_t)|cp  c|jp  c, msc_skip|jp  msc_cond|.msc_c70"
	If clausulasUsed (&H71) Then W "; IF TIMER <= n|cp  0x71|jr  nz, msc_c71|call msc_read_vbyte|ld  hl, _timer_t|cp  (hl)|jp  c, msc_skip|jp  msc_cond|.msc_c71"
	If clausulasUsed (&H80) Then W "; IF LEVEL = n|cp  0x80|jr  nz, msc_c80|call msc_read_vbyte|ld  hl, _level|cp  (hl)|jp  nz, msc_skip|jp  msc_cond|.msc_c80"
	W "; (IF TRUE, 0xF0, and anything else: nothing to check)|jp  msc_cond"
	W ""
	W ".msc_skip"
	W "; The next clause|ld  hl, (msc_next)|ld  (_script), hl|jp  msc_clause"
	W ""
	W ".msc_actions"
	W "call msc_read_byte|cp  0xFF|jp  z, msc_skip"
	If actionsUsed (&H00) Then W "; SET ITEM x = n|cp  0x00|jr  nz, msc_a00|call msc_read_xy|ld  hl, _items|add hl, de|ld  (hl), a|call _display_items|jp  msc_actions|.msc_a00"
	If actionsUsed (&H01) Then W "; SET FLAG x = n|cp  0x01|jr  nz, msc_a01|call msc_read_xy|call msc_flag_hl|ld  (hl), c|jp  msc_actions|.msc_a01"
	If actionsUsed (&H10) Then W "; INC FLAG x, n|cp  0x10|jr  nz, msc_a10|call msc_read_xy|call msc_flag_hl|ld  a, (hl)|add a, c|ld  (hl), a|jp  msc_actions|.msc_a10"
	If actionsUsed (&H11) Then W "; DEC FLAG x, n|cp  0x11|jr  nz, msc_a11|call msc_read_xy|call msc_flag_hl|ld  a, (hl)|sub c|ld  (hl), a|jp  msc_actions|.msc_a11"
	If actionsUsed (&H12) Then W "; ADD FLAGS x, y|cp  0x12|jr  nz, msc_a12|call msc_read_xy|push de|ld  a, c|call msc_flag_a|ld  c, a|pop de|call msc_flag_hl|ld  a, (hl)|add a, c|ld  (hl), a|jp  msc_actions|.msc_a12"
	If actionsUsed (&H13) Then W "; SUB FLAGS x, y|cp  0x13|jr  nz, msc_a13|call msc_read_xy|push de|ld  a, c|call msc_flag_a|ld  c, a|pop de|call msc_flag_hl|ld  a, (hl)|sub c|ld  (hl), a|jp  msc_actions|.msc_a13"
	If actionsUsed (&H14) Then W "; SWAP FLAGS x, y|cp  0x14|jr  nz, msc_a14|call msc_read_xy|call msc_flag_hl|push hl|ld  e, c|call msc_flag_hl|pop de|ld  a, (de)|ld  c, (hl)|ld  (hl), a|ld  a, c|ld  (de), a|jp  msc_actions|.msc_a14"
	If actionsUsed (&H15) Then W "; FLIPFLOP x|cp  0x15|jr  nz, msc_a15|call msc_read_vbyte|ld  e, a|call msc_flag_hl|ld  a, 1|sub (hl)|ld  (hl), a|jp  msc_actions|.msc_a15"
	If actionsUsed (&H20) Then W "; SET TILE (x, y) = n|cp  0x20|jr  nz, msc_a20|call msc_read_xy|ld  a, e|ld  (__x), a|ld  a, c|ld  (__y), a|call msc_read_vbyte|call msc_tile_beh|call _update_tile|jp  msc_actions|.msc_a20"
	If actionsUsed (&H21) Then W "; SET BEH (x, y) = n|cp  0x21|jr  nz, msc_a21|call msc_read_xy|ld  a, c|add a, a|add a, a|add a, a|add a, a|sub c|add a, e|ld  e, a|push de|call msc_read_vbyte|pop de|ld  hl, _map_attr|add hl, de|ld  (hl), a|jp  msc_actions|.msc_a21"
	If actionsUsed (&H30) Then W "; INC LIFE n|cp  0x30|jr  nz, msc_a30|call msc_read_vbyte|ld  hl, _p_life|add a, (hl)|ld  (hl), a|jp  msc_actions|.msc_a30"
	If actionsUsed (&H31) Then W "; DEC LIFE n|cp  0x31|jr  nz, msc_a31|call msc_read_vbyte|ld  c, a|ld  a, (_p_life)|sub c|ld  (_p_life), a|jp  msc_actions|.msc_a31"
	If actionsUsed (&H32) Then W "; FLICKER|cp  0x32|jr  nz, msc_a32|ld  a, (_p_estado)|or  0 + EST_PARP|ld  (_p_estado), a|ld  a, 50|ld  (_p_ct_estado), a|jp  msc_actions|.msc_a32"
	If actionsUsed (&H40) Then W "; INC OBJECTS n|cp  0x40|jr  nz, msc_a40|call msc_read_vbyte|ld  hl, _p_objs|add a, (hl)|ld  (hl), a|jp  msc_actions|.msc_a40"
	If actionsUsed (&H41) Then W "; DEC OBJECTS n|cp  0x41|jr  nz, msc_a41|call msc_read_vbyte|ld  c, a|ld  a, (_p_objs)|sub c|ld  (_p_objs), a|jp  msc_actions|.msc_a41"
	If actionsUsed (&H50) Then W "; PRINT_TILE_AT (x, y) = n|cp  0x50|jr  nz, msc_a50|call msc_read_xy|ld  a, e|ld  (__x), a|ld  a, c|ld  (__y), a|call msc_read_vbyte|ld  (__t), a|call _draw_coloured_tile|call _invalidate_tile|jp  msc_actions|.msc_a50"
	If actionsUsed (&H51) Then W "; SET_FIRE_ZONE x1, y1, x2, y2|cp  0x51|jr  nz, msc_a51|call msc_read_byte|ld  (_fzx1), a|call msc_read_byte|ld  (_fzy1), a|call msc_read_byte|ld  (_fzx2), a|call msc_read_byte|ld  (_fzy2), a|ld  a, 1|ld  (_f_zone_ac), a|jp  msc_actions|.msc_a51"
	If actionsUsed (&H52) Then W "; INVALIDATE|cp  0x52|jr  nz, msc_a52|call _invalidate_viewport|jp  msc_actions|.msc_a52"
	If actionsUsed (&H68) Then W "; SETXY x, y|cp  0x68|jr  nz, msc_a68|call msc_reloc|jp  msc_actions|.msc_a68"
	If actionsUsed (&H69) Then W "; WARP_TO_LEVEL l, n, x, y, silent|cp  0x69|jr  nz, msc_a69|call msc_read_vbyte|ld  (_level), a|call msc_read_vbyte|ld  (_n_pant), a|ld  a, 99|ld  (_o_pant), a|call msc_reloc|call msc_read_vbyte|ld  (_silent_level), a|ld  a, 3|ld  (_script_result), a|ret|.msc_a69"
	If actionsUsed (&H6A) Then W "; SETY y|cp  0x6A|jr  nz, msc_a6A|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld  (_gpy), a|call msc_px|ld  (_p_y), hl|call msc_stop|jp  msc_actions|.msc_a6A"
	If actionsUsed (&H6B) Then W "; SETX x|cp  0x6B|jr  nz, msc_a6B|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|ld  (_gpx), a|call msc_px|ld  (_p_x), hl|call msc_stop|jp  msc_actions|.msc_a6B"
	If actionsUsed (&H6D) Then W "; WARP_TO n, x, y|cp  0x6D|jr  nz, msc_a6D|call msc_read_vbyte|ld  (_n_pant), a|ld  a, 99|ld  (_o_pant), a|jp  msc_reloc|.msc_a6D"
	If actionsUsed (&H6E) Then
		W "; REDRAW: the screen again, from map_buff and map_attr|cp  0x6E|jr  nz, msc_a6E|xor a|ld  (_sc_x), a|ld  (_sc_y), a|ld  (_sc_c), a"
		W ".msc_a6E_loop|ld  a, (_sc_x)|ld  (__x), a|ld  a, (_sc_y)|ld  (__y), a|ld  a, (_sc_c)|ld  e, a|ld  d, 0|ld  hl, _map_attr|add hl, de|ld  a, (hl)|ld  (__n), a|ld  hl, _map_buff|add hl, de|ld  a, (hl)|ld  (__t), a|call _update_tile"
		W "ld  a, (_sc_x)|inc a|cp  15|jr  nz, msc_a6E_x|ld  hl, _sc_y|inc (hl)|xor a|.msc_a6E_x|ld  (_sc_x), a|ld  hl, _sc_c|inc (hl)|ld  a, (hl)|cp  150|jr  nz, msc_a6E_loop|jp  msc_actions|.msc_a6E"
	End If
	If actionsUsed (&H6F) Then W "; REENTER: the screen again (and its ENTERING sections)|cp  0x6F|jr  nz, msc_a6F|ld  a, 99|ld  (_o_pant), a|ret|.msc_a6F"
	If actionsUsed (&H70) Then W "; SET_TIMER t, frames|cp  0x70|jr  nz, msc_a70|call msc_read_vbyte|ld  (_timer_t), a|call msc_read_vbyte|ld  (_timer_frames), a|xor a|ld  (_timer_count), a|ld  (_timer_zero), a|jp  msc_actions|.msc_a70"
	If actionsUsed (&H71) Then W "; TIMER_START|cp  0x71|jr  nz, msc_a71|ld  a, 1|ld  (_timer_on), a|jp  msc_actions|.msc_a71"
	If actionsUsed (&H72) Then W "; TIMER_STOP|cp  0x72|jr  nz, msc_a72|xor a|ld  (_timer_on), a|jp  msc_actions|.msc_a72"
	If actionsUsed (&H80) Then W "; ENEMY n ON|cp  0x80|jr  nz, msc_a80|call msc_enemy|ld  a, (hl)|and 0xEF|ld  (hl), a|jp  msc_actions|.msc_a80"
	If actionsUsed (&H81) Then W "; ENEMY n OFF|cp  0x81|jr  nz, msc_a81|call msc_enemy|ld  a, (hl)|or  0x10|ld  (hl), a|jp  msc_actions|.msc_a81"
	If actionsUsed (&H83) Then W "; ENEMY n TYPE t|cp  0x83|jr  nz, msc_a83|call msc_enemy|push hl|call msc_read_vbyte|pop hl|ld  c, a|ld  a, (hl)|and 0x10|or  c|ld  (hl), a|jp  msc_actions|.msc_a83"
	If actionsUsed (&HE0) Then
		W "; SOUND n|cp  0xE0|jr  nz, msc_aE0|call msc_read_vbyte"
		W "#ifndef SOUND_NONE|#ifdef SOUND_WYZ_FASTCALL|ld  l, a|call _wyz_play_sound|#else|call playsfx|#endif|#endif"
		W "jp  msc_actions|.msc_aE0"
	End If
	If actionsUsed (&HE1) Then W "; SHOW|cp  0xE1|jr  nz, msc_aE1|#ifdef CPC|ld  hl, 1|push hl|call _cpc_UpdateNow|pop hl|#else|call sp_UpdateNow|#endif|jp  msc_actions|.msc_aE1"
	If actionsUsed (&HE2) Then W "; RECHARGE|cp  0xE2|jr  nz, msc_aE2|ld  a, 0 + PLAYER_LIFE|ld  (_p_life), a|jp  msc_actions|.msc_aE2"
	If actionsUsed (&HE3) Then
		W "; TEXT: characters (- 32) up to 0xEE, at LINE_OF_TEXT_X, LINE_OF_TEXT|cp  0xE3|jr  nz, msc_aE3|ld  a, 0 + LINE_OF_TEXT_X|ld  (_sc_x), a"
		W ".msc_aE3_loop|call msc_read_byte|cp  0xEE|jp  z, msc_actions|#ifdef CPC|ld  (__t), a|ld  a, (_sc_x)|ld  (__x), a|ld  a, 0 + LINE_OF_TEXT|ld  (__y), a|call _print_tile_char|#else|ld  e, a|ld  d, 0|ld  hl, 0 + LINE_OF_TEXT|push hl|ld  a, (_sc_x)|ld  l, a|push hl|ld  hl, 0 + LINE_OF_TEXT_ATTR|push hl|push de|call sp_PrintAtInv|pop hl|pop hl|pop hl|pop hl|#endif|ld  hl, _sc_x|inc (hl)|jr  msc_aE3_loop|.msc_aE3"
	End If
	If actionsUsed (&HE4) Then W "; EXTERN n|cp  0xE4|jr  nz, msc_aE4|call msc_read_byte|ld  l, a|ld  h, 0|push hl|call _do_extern_action|pop hl|jp  msc_actions|.msc_aE4"
	If actionsUsed (&HE8) Then W "; EXTERN_E n, m|cp  0xE8|jr  nz, msc_aE8|call msc_read_byte|ld  l, a|ld  h, 0|push hl|call msc_read_byte|ld  l, a|ld  h, 0|push hl|call _do_extern_action|pop hl|pop hl|jp  msc_actions|.msc_aE8"
	If actionsUsed (&HE5) Then
		W "; PAUSE n|cp  0xE5|jr  nz, msc_aE5|call msc_read_byte"
		W "#ifdef MODE_128K|or  a|jp  z, msc_actions|ld  b, a|.msc_aE5_loop|halt|djnz msc_aE5_loop|#else|ld  l, a|ld  h, 0|push hl|call _espera_activa|pop hl|#endif"
		W "jp  msc_actions|.msc_aE5"
	End If
	If actionsUsed (&HE6) Then
		W "; MUSIC n (0xFF: off; with music: ZX 128K, CPC)|cp  0xE6|jr  nz, msc_aE6|call msc_read_vbyte"
		W "#ifdef HAS_MUSIC|cp  0xFF|jr  nz, msc_aE6_play|call _wyz_stop_sound|jp  msc_actions|.msc_aE6_play|ld  l, a|call _wyz_play_music|#endif"
		W "jp  msc_actions|.msc_aE6"
	End If
	If actionsUsed (&HE7) Then W "; REDRAW_ITEMS|cp  0xE7|jr  nz, msc_aE7|call _display_items|jp  msc_actions|.msc_aE7"
	If actionsUsed (&HF0) Then W "; GAME OVER|cp  0xF0|jr  nz, msc_aF0|ld  a, 2|ld  (_script_result), a|ret|.msc_aF0"
	If actionsUsed (&HF1) Then W "; WIN|cp  0xF1|jr  nz, msc_aF1|ld  a, 1|ld  (_script_result), a|ret|.msc_aF1"
	If actionsUsed (&HF2) Then W "; BREAK|cp  0xF2|ret z"
	If actionsUsed (&HF3) Then W "; GAME_ENDING|cp  0xF3|jr  nz, msc_aF3|ld  a, 4|ld  (_script_result), a|ret|.msc_aF3"
	If actionsUsed (&HF4) Then
		W "; DECORATIONS: (x * 16 + y, tile)... 0xFF|cp  0xF4|jr  nz, msc_aF4"
		If rampage Then
			W ".msc_aF4_loop|call msc_read_byte|cp  0xFF|jp  z, msc_actions|ld  c, a|and 15|ld  (__y), a|ld  a, c|srl a|srl a|srl a|srl a|ld  (__x), a|call msc_read_byte|call msc_tile_beh|call _update_tile|jr  msc_aF4_loop"
		Else
			W "ld  hl, (_script)|call _draw_decorations_loop|inc hl|ld  (_script), hl|jp  msc_actions"
		End If
		W ".msc_aF4"
	End If
	W "jp  msc_actions"
	W ""

	' The helpers
	W "; A byte of the script, in A (and the script goes on)|.msc_read_byte"
	If rampage Then W "di|ld  b, SCRIPT_PAGE|call SetRAMBank"
	W "ld  hl, (_script)|ld  a, (hl)|inc hl|ld  (_script), hl"
	If rampage Then W "push af|ld  b, 0|call SetRAMBank|ei|pop af"
	W "ret"
	W "; A value: a number, or (bit 7) flags [n & 127]|.msc_read_vbyte|call msc_read_byte|bit 7, a|ret z|and 127"
	W "; A = flags [A]|.msc_flag_a|ld  e, a|ld  d, 0|ld  hl, _flags|add hl, de|ld  a, (hl)|ret"
	W "; E = x, C = y (values)|.msc_read_xy|call msc_read_vbyte|push af|call msc_read_vbyte|ld  c, a|pop af|ld  e, a|ld  d, 0|ld  a, c|ret"
	W "; HL = flags + E|.msc_flag_hl|ld  d, 0|ld  hl, _flags|add hl, de|ret"
	If clausulasUsed (&H10) Or clausulasUsed (&H11) Or clausulasUsed (&H12) Or clausulasUsed (&H13) Then
		W "; flags [x] compared with n (cp n)|.msc_flag_n|call msc_read_xy|ld  a, e|call msc_flag_a|cp  c|ret"
	End If
	If clausulasUsed (&H14) Or clausulasUsed (&H15) Or clausulasUsed (&H16) Or clausulasUsed (&H17) Then
		W "; flags [x] compared with flags [y]|.msc_flag_flag|call msc_read_xy|push de|ld  a, c|call msc_flag_a|ld  c, a|pop de|ld  a, e|call msc_flag_a|cp  c|ret"
	End If
	If clausulasUsed (&H03) Or clausulasUsed (&H04) Then
		W "; items [x] compared with n|.msc_item_n|call msc_read_xy|ld  hl, _items|add hl, de|ld  a, (hl)|cp  c|ret"
	End If
	If clausulasUsed (&H01) Or clausulasUsed (&H02) Then
		W "; Z if item A is in items []|.msc_search|ld  c, a|ld  hl, _items|ld  b, 0 + MSC_MAXITEMS|.msc_search_loop|ld  a, (hl)|cp  c|ret z|inc hl|djnz msc_search_loop|or  1|ret"
	End If
	If clausulasUsed (&H20) Then
		W "; Carry if A is within 15 of C|.msc_near|sub c|jr  nc, msc_near_pos|neg|.msc_near_pos|cp  16|ret"
	End If
	If clausulasUsed (&H21) Or clausulasUsed (&H22) Then
		W "; Carry if x1 <= A <= x2 (two bytes of the script)|.msc_in|push af|call msc_read_byte|ld  c, a|call msc_read_byte|ld  b, a|pop af|cp  c|jr  c, msc_in_no|ld  c, a|ld  a, b|cp  c|ccf|ret nc|scf|ret|.msc_in_no|and a|ret"
	End If
	If actionsUsed (&H20) Or (actionsUsed (&HF4) And rampage) Then
		W "; _t = A, _n = behs [A]|.msc_tile_beh|ld  (__t), a|ld  e, a|ld  d, 0|ld  hl, _behs|add hl, de|ld  a, (hl)|ld  (__n), a|ret"
	End If
	If actionsUsed (&H68) Or actionsUsed (&H69) Or actionsUsed (&H6A) Or actionsUsed (&H6B) Or actionsUsed (&H6D) Then
		W "; HL = A << 6 (pixels to p_x, p_y)|.msc_px|ld  l, a|ld  h, 0|add hl, hl|add hl, hl|add hl, hl|add hl, hl|add hl, hl|add hl, hl|ret"
		W "; The player stops|.msc_stop|ld  hl, 0|ld  (_p_vx), hl|ld  (_p_vy), hl|ret"
		W "; The player to tile (x, y), stopped|.msc_reloc|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|call msc_px|ld  (_p_x), hl|call msc_read_vbyte|add a, a|add a, a|add a, a|add a, a|call msc_px|ld  (_p_y), hl|jr  msc_stop"
	End If
	If actionsUsed (&H80) Or actionsUsed (&H81) Or actionsUsed (&H83) Then
		W "; HL = &malotes [enoffs + n].t|.msc_enemy|call msc_read_vbyte|ld  e, a|ld  d, 0|ld  hl, (_enoffs)|add hl, de"
		W "#ifdef PLAYER_CAN_FIRE|ld  d, h|ld  e, l|add hl, hl|add hl, hl|add hl, hl|add hl, de|add hl, de|#else|ld  d, h|ld  e, l|add hl, hl|add hl, hl|add hl, hl|add hl, de|#endif"
		W "ld  de, _malotes + 8|add hl, de|ret"
	End If
	W ".msc_next|defw 0"
	C "	#endasm"
	C "}"
	Close #fI
	Print "Wrote the interpreter to " & fName
End Sub

' grammar=file with v=5.X: the language, for the Churrera's script editor
Sub writeGrammar5 (fName As String)
	Dim As Integer f = FreeFile
	Dim As String Q = Chr (34)
	Open fName For Output As #f
	Print #f, "{"
	Print #f, Chr (9) & Q & "msc" & Q & ": " & Q & "4.8.20261111" & Q & ", " & Q & "mode" & Q & ": " & Q & "5.X" & Q & ","
	Print #f, Chr (9) & Q & "comment" & Q & ": " & Q & "#" & Q & ", " & Q & "keywords" & Q & ": [" & Q & "IF" & Q & ", " & Q & "THEN" & Q & ", " & Q & "END" & Q & "],"
	Print #f, Chr (9) & Q & "values" & Q & ": " & Q & "a number, #n (the value of flag n), or $ALIAS (DEFALIAS ... END)" & Q & ","
	Print #f, Chr (9) & Q & "sections" & Q & ": ["
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "ENTERING GAME" & Q & ", " & Q & "help" & Q & ": " & Q & "Once, when a game (a level) starts." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "ENTERING ANY" & Q & ", " & Q & "help" & Q & ": " & Q & "Every time a screen is entered, before ENTERING SCREEN n." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "ENTERING SCREEN n" & Q & ", " & Q & "help" & Q & ": " & Q & "When screen n is entered (n, m...: several screens)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "PRESS_FIRE AT ANY" & Q & ", " & Q & "help" & Q & ": " & Q & "The action key, a tile with behaviour 128 or the fire zone; before PRESS_FIRE AT SCREEN n." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "PRESS_FIRE AT SCREEN n" & Q & ", " & Q & "help" & Q & ": " & Q & "The same, in screen n." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "ON_TIMER_OFF" & Q & ", " & Q & "help" & Q & ": " & Q & "The timer got to 0 (TIMER_SCRIPT_0)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "PLAYER_KILLS_ENEMY" & Q & ", " & Q & "help" & Q & ": " & Q & "Every enemy killed." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "END_OF_LEVEL" & Q & ", " & Q & "help" & Q & ": " & Q & "Ends the scripts of a level (a game with levels: one per level, in order)." & Q & " }"
	Print #f, Chr (9) & "],"
	Print #f, Chr (9) & Q & "conditions" & Q & ": ["
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF FLAG f = v" & Q & ", " & Q & "help" & Q & ": " & Q & "Flag f is v (v: a number, #n the value of flag n, $ALIAS)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF FLAG f <> v" & Q & ", " & Q & "help" & Q & ": " & Q & "Flag f is not v." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF FLAG f < v" & Q & ", " & Q & "help" & Q & ": " & Q & "Flag f is less than v." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF FLAG f > v" & Q & ", " & Q & "help" & Q & ": " & Q & "Flag f is more than v." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF FLAG f = FLAG g" & Q & ", " & Q & "help" & Q & ": " & Q & "Flag f is flag g (<, >, <> too)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF PLAYER_TOUCHES x, y" & Q & ", " & Q & "help" & Q & ": " & Q & "The player is on tile (x, y)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF PLAYER_IN_X x1, x2" & Q & ", " & Q & "help" & Q & ": " & Q & "The player is between pixels x1 and x2." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF PLAYER_IN_Y y1, y2" & Q & ", " & Q & "help" & Q & ": " & Q & "The player is between tiles y1 and y2." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF PLAYER_IN_X_TILES x1, x2" & Q & ", " & Q & "help" & Q & ": " & Q & "The player is between tiles x1 and x2." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF PLAYER_IN_Y_TILES y1, y2" & Q & ", " & Q & "help" & Q & ": " & Q & "The player is between tiles y1 and y2." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF ALL_ENEMIES_DEAD" & Q & ", " & Q & "help" & Q & ": " & Q & "Every enemy killed (BODY_COUNT_ON)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF ENEMIES_KILLED_EQUALS n" & Q & ", " & Q & "help" & Q & ": " & Q & "n enemies killed." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF PLAYER_HAS_OBJECTS" & Q & ", " & Q & "help" & Q & ": " & Q & "The player has objects." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF OBJECT_COUNT = n" & Q & ", " & Q & "help" & Q & ": " & Q & "The player has n objects." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF NPANT n" & Q & ", " & Q & "help" & Q & ": " & Q & "The player is in screen n." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF NPANT_NOT n" & Q & ", " & Q & "help" & Q & ": " & Q & "The player is not in screen n." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF JUST_PUSHED" & Q & ", " & Q & "help" & Q & ": " & Q & "A box was just pushed (PUSHING_ACTION)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF LEVEL = n" & Q & ", " & Q & "help" & Q & ": " & Q & "The level is n (from 0)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "IF TRUE" & Q & ", " & Q & "help" & Q & ": " & Q & "Always." & Q & " }"
	Print #f, Chr (9) & "],"
	Print #f, Chr (9) & Q & "commands" & Q & ": ["
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SET FLAG f = v" & Q & ", " & Q & "help" & Q & ": " & Q & "Flag f takes the value v." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "INC FLAG f, v" & Q & ", " & Q & "help" & Q & ": " & Q & "Adds v to flag f." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "DEC FLAG f, v" & Q & ", " & Q & "help" & Q & ": " & Q & "Takes v from flag f." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "ADD FLAGS a, b" & Q & ", " & Q & "help" & Q & ": " & Q & "Adds flag b to flag a." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SUB FLAGS a, b" & Q & ", " & Q & "help" & Q & ": " & Q & "Takes flag b from flag a." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SWAP a, b" & Q & ", " & Q & "help" & Q & ": " & Q & "Flags a and b swap their values." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "FLIPFLOP f" & Q & ", " & Q & "help" & Q & ": " & Q & "Flag f becomes 1 - f." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SET TILE (x, y) = t" & Q & ", " & Q & "help" & Q & ": " & Q & "Tile t at (x, y), with its behaviour." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SET BEH (x, y) = b" & Q & ", " & Q & "help" & Q & ": " & Q & "Behaviour b at (x, y)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "PRINT_TILE_AT (x, y) = t" & Q & ", " & Q & "help" & Q & ": " & Q & "Draws tile t at (x, y), in characters (the map doesn't change)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "INC LIFE n" & Q & ", " & Q & "help" & Q & ": " & Q & "Adds n to the life." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "DEC LIFE n" & Q & ", " & Q & "help" & Q & ": " & Q & "Takes n from the life." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "RECHARGE" & Q & ", " & Q & "help" & Q & ": " & Q & "All the life back." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "INC OBJECTS n" & Q & ", " & Q & "help" & Q & ": " & Q & "Adds n objects." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "DEC OBJECTS n" & Q & ", " & Q & "help" & Q & ": " & Q & "Takes n objects." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "FLICKER" & Q & ", " & Q & "help" & Q & ": " & Q & "The player flickers (can't be hurt for a while)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SET_FIRE_ZONE x1, y1, x2, y2" & Q & ", " & Q & "help" & Q & ": " & Q & "The fire zone, in pixels (ENABLE_FIRE_ZONE): the player in it runs PRESS_FIRE." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SET_FIRE_ZONE_TILES x1, y1, x2, y2" & Q & ", " & Q & "help" & Q & ": " & Q & "The same, in tiles." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "WARP_TO n, x, y" & Q & ", " & Q & "help" & Q & ": " & Q & "The player goes to screen n, tile (x, y)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "WARP_TO_LEVEL l, n, x, y, s" & Q & ", " & Q & "help" & Q & ": " & Q & "The player goes to level l, screen n, tile (x, y); s 1: silently (no level screen)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SETX x" & Q & ", " & Q & "help" & Q & ": " & Q & "The player to tile column x." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SETY y" & Q & ", " & Q & "help" & Q & ": " & Q & "The player to tile row y." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SETXY x, y" & Q & ", " & Q & "help" & Q & ": " & Q & "The player to tile (x, y)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "REDRAW" & Q & ", " & Q & "help" & Q & ": " & Q & "Draws the screen again." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "REENTER" & Q & ", " & Q & "help" & Q & ": " & Q & "Enters the screen again (ENTERING runs again)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SET_TIMER v, r" & Q & ", " & Q & "help" & Q & ": " & Q & "The timer: value v, refill r (TIMER_ENABLE)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "TIMER_START" & Q & ", " & Q & "help" & Q & ": " & Q & "Starts the timer." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "TIMER_STOP" & Q & ", " & Q & "help" & Q & ": " & Q & "Stops the timer." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "ENEMY n ON" & Q & ", " & Q & "help" & Q & ": " & Q & "Enemy n of the screen comes back." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "ENEMY n OFF" & Q & ", " & Q & "help" & Q & ": " & Q & "Enemy n of the screen goes away." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "ENEMY n TYPE t" & Q & ", " & Q & "help" & Q & ": " & Q & "Enemy n of the screen becomes of type t." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "TEXT HELLO_WORLD" & Q & ", " & Q & "help" & Q & ": " & Q & "Prints the text (_ is a space) at LINE_OF_TEXT." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SOUND n" & Q & ", " & Q & "help" & Q & ": " & Q & "Plays sound effect n." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "MUSIC n" & Q & ", " & Q & "help" & Q & ": " & Q & "Plays song n (ZX128, CPC); MUSIC OFF stops it." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "SHOW" & Q & ", " & Q & "help" & Q & ": " & Q & "Puts the sprites on the screen now." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "PAUSE n" & Q & ", " & Q & "help" & Q & ": " & Q & "Waits n frames." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "EXTERN n" & Q & ", " & Q & "help" & Q & ": " & Q & "Runs your code: do_extern_action (n), my/extern.h (ENABLE_EXTERN_CODE)." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "DECORATIONS" & Q & ", " & Q & "help" & Q & ": " & Q & "Many tiles at once: one line x, y, t each, then END." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "WIN GAME" & Q & ", " & Q & "help" & Q & ": " & Q & "The game (or the level) is won." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "GAME OVER" & Q & ", " & Q & "help" & Q & ": " & Q & "The game is lost." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "GAME_ENDING" & Q & ", " & Q & "help" & Q & ": " & Q & "The ending, now." & Q & " },"
	Print #f, Chr (9) & Chr (9) & "{ " & Q & "syntax" & Q & ": " & Q & "BREAK" & Q & ", " & Q & "help" & Q & ": " & Q & "Ends the section here." & Q & " }"
	Print #f, Chr (9) & "],"
	Print #f, Chr (9) & Q & "expressions" & Q & ": [],"
	Print #f, Chr (9) & Q & "blocks" & Q & ": [{ " & Q & "start" & Q & ": [" & Q & "DECORATIONS" & Q & "], " & Q & "line" & Q & ": " & Q & "x, y, t" & Q & ", " & Q & "end" & Q & ": [" & Q & "END" & Q & "], " & Q & "help" & Q & ": " & Q & "A tile t at (x, y): x 0-14, y 0-9." & Q & " }],"
	Print #f, Chr (9) & Q & "variables" & Q & ": []"
	Print #f, "}"
	Close #f
End Sub

End Namespace
