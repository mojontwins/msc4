' MSC 4 for MK1 v3.2
' v=3 (target=zx, cpc) grammar=file: its language, as JSON, for editors (the
' Churrera's script editor). Copyleft 2026 The Mojon Twins
'
' Included at the end of msc4.bas, after msc4zx81.bas: z81List, z81Item...
' write the JSON (in z81Out). MK1v6's own commands, which v=3 also takes, are
' not here: MK1 v3.2 doesn't have what they need.

Sub writeGrammarV32 (fName As String)
	z81Out = FreeFile
	If Open (fName For Output As #z81Out) Then Print "**ERROR** can't write " & fName: End 1

	Print #z81Out, "{"
	Print #z81Out, Chr (9) & """mode"": ""3"", ""comment"": ""#"", ""keywords"": [""IF"", ""THEN"", ""END""],"
	Print #z81Out, Chr (9) & """values"": ""a number from 0 to 254, $n or FLAG n (a flag), $$n (the flag whose number is in flag n), %ALIAS, &%ALIAS (the number of its flag), a variable, or an expression"","

	z81List "directives"
	z81Item "ALIAS %NAME = n", "A name for flag n."
	z81Item "ROOMS = n", "Screens of the map. The Churrera's build doesn't need it."
	z81Item "ITEM SLOT = n", "Flag n has the item the player carries (GET ITEM SET). The same as ITEM_FLAG in config.h."
	z81Item "ITEM EMPTY = n", "What the item slot has when it is empty (0 if not set)."
	z81Item "TEXT WIDTH = n", "Letters per line of TEXT BOX (24 if not set)."
	z81Item "FASTNPANT", "IF NPANT = n has its own code: faster, and a bit bigger."
	z81Item "NOINDEXED", "The script has no sections for a screen (NO_INDEXED_SCRIPTING in config.h)."
	z81ListEnd

	z81List "sections"
	z81Item "ENTERING GAME", "Once, when a game starts, before the first screen."
	z81Item "ENTERING ANY", "Every time a screen is entered, before ENTERING SCREEN n."
	z81Item "ENTERING SCREEN n", "When screen n is entered. Several may share it: ENTERING SCREEN 1, 4."
	z81Item "PRESS_FIRE AT ANY", "The action key (SCRIPTING_DOWN, SCRIPTING_KEY_M, or fire), before PRESS_FIRE AT SCREEN n."
	z81Item "PRESS_FIRE AT SCREEN n", "The same, in screen n. Several may share it: PRESS_FIRE AT SCREEN 1, 4."
	z81Item "PLAYER GOT SOMETHING", "The player takes a hotspot. HOTSPOT says which."
	z81Item "PLAYER KILLS ENEMY", "Every enemy killed. EN_T, EN_N, EN_X, EN_Y say which."
	z81Item "SPECIAL TILE TOUCHED", "The player is on a tile with behaviour 128. TX, TY, TN say which."
	z81Item "ENEMY TOUCHED", "An enemy touches the player. EN_T, EN_N, EN_X, EN_Y say which."
	z81Item "SUB name", "Commands to run from other places, with CALL name."
	z81ListEnd

	z81List "conditions"
	z81Item "IF $f = v", "Flag f is v. Both sides can be any value."
	z81Item "IF $f <> v", "Flag f is not v."
	z81Item "IF $f < v", "Flag f is less than v."
	z81Item "IF $f > v", "Flag f is more than v."
	z81Item "IF $f <= v", "Flag f is v or less."
	z81Item "IF $f >= v", "Flag f is v or more."
	z81Item "IF NPANT = n", "The player is in screen n."
	z81Item "IF PLAYER TOUCHES x, y", "The middle of the player is on tile (x, y)."
	z81Item "IF PLAYER AT x, y", "The same as PLAYER TOUCHES."
	z81Item "IF PLAYER IN_X x1, x2", "The player is between x1 and x2, in pixels, both included."
	z81Item "IF PLAYER IN_Y y1, y2", "The player is between y1 and y2, in pixels, both included."
	z81Item "IF PLAYER FALLING", "The player is going down, not on the floor."
	z81Item "IF PLAYER NOT FALLING", "The player is not falling."
	z81Item "IF PLAYER STILL", "The player is not moving."
	z81Item "IF TRUE", "Always."
	z81ListEnd

	z81List "commands"
	z81Item "SET $f = v", "Flag f (or a variable that can be changed) takes the value v. SET can be left out."
	z81Item "INC $f, v", "Adds v to flag f (or a variable)."
	z81Item "DEC $f, v", "Takes v from flag f (or a variable)."
	z81Item "ADD FLAGS a, b", "Adds flag b to flag a (INC $a, $b)."
	z81Item "SUB FLAGS a, b", "Takes flag b from flag a (DEC $a, $b)."
	z81Item "SET TILE (x, y) = t", "Tile t at (x, y), with its behaviour, until the screen is entered again."
	z81Item "SET BEH (x, y) = b", "Behaviour b at (x, y). It looks the same."
	z81Item "PRINT TILE (x, y) = t", "Draws tile t at (x, y). It behaves the same."
	z81Item "DECOS", "Many tiles at once: then one line x, y, t for each, and END."
	z81Item "GET ITEM SET $f", "If the item slot (ITEM SLOT) is empty, takes the tile where the player is and sets flag f to 1."
	z81Item "WARP TO n, x, y", "The player goes to screen n, tile (x, y)."
	z81Item "TEXT BOX ""...""", "Shows the text with textbox (), in dev/extern.h (ENABLE_ENCODED_TEXT). Capitals only."
	z81Item "TEXT ""...""", "Prints the text at TEXT_X, TEXT_Y."
	z81Item "SOUND n", "Plays sound effect n."
	z81Item "SHOW", "Draws the changes now."
	z81Item "PAUSE n", "Waits n fiftieths of a second."
	z81Item "RECHARGE", "All the life back (PLAYER_LIFE)."
	z81Item "EXTERN n, m", "Runs the game code, do_extern_action (n, m), in dev/extern.h. m is 0 if left out."
	z81Item "CALL name", "Runs SUB name."
	z81Item "BREAK", "Ends the section, or the SUB."
	z81Item "RERUN v", "Runs the section again, with PARAM = v."
	z81Item "WIN GAME", "The game is won."
	z81Item "GAME OVER", "The game is lost."
	z81ListEnd

	z81List "expressions"
	z81Item "TILE AT (x, y)", "The tile at (x, y) of the screen."
	z81Item "BEH AT (x, y)", "The behaviour at (x, y) of the screen."
	z81Item "DIALOG ""a"", ""b"", ""c""", "Shows a menu of up to 3 options with dialog (), in dev/extern.h (ENABLE_DIALOG): 1, 2 or 3."
	z81Item "EMPTY", "What the item slot has when it is empty (ITEM EMPTY)."
	z81ListEnd

	Print #z81Out, Chr (9) & """blocks"": [{ ""start"": [""DECOS"", ""DECORATIONS""], ""line"": ""x, y, t"", ""end"": [""END""], ""help"": ""Tile t at (x, y): x 0-14, y 0-9."" }],"

	z81List "variables"
	z81VarItem "NPANT", &HFE, -1, "The screen."
	z81VarItem "OPANT", &HEA, -1, "The screen the player came from. 255 when a game starts."
	z81VarItem "PX", &HFD, -1, "The x of the player, in pixels."
	z81VarItem "PY", &HFC, -1, "The y of the player, in pixels."
	z81VarItem "TX", &HF8, 0, "The tile column under the middle of the player."
	z81VarItem "TY", &HF7, 0, "The tile row under the middle of the player."
	z81VarItem "TN", &HF6, 0, "The tile under the middle of the player."
	z81VarItem "LIFE", &HF9, -1, "Life."
	z81VarItem "OBJS", &HFA, -1, "Objects taken."
	z81VarItem "KILLED", &HFB, -1, "Enemies killed."
	z81VarItem "HOTSPOT", &HF5, 0, "The type of the hotspot just touched."
	z81VarItem "HIDE_HOTSPOTS", &HF0, -1, "1: hotspots are not shown."
	z81VarItem "DONT_MAKE_FANTIES", &HEF, -1, "1: no fanties come out (RANDOM_RESPAWN)."
	z81VarItem "EN_T", &HEE, -1, "The enemy (killed, or touching the player): its type."
	z81VarItem "EN_N", &HED, 0, "Its number in the screen (0-2)."
	z81VarItem "EN_X", &HEC, -1, "Its x, in pixels."
	z81VarItem "EN_Y", &HEB, -1, "Its y, in pixels."
	z81VarItem "PARAM", &HE9, -1, "The value of RERUN. 255 if the section was not run again."
	z81ListEnd -1

	Print #z81Out, "}"
	Close #z81Out
End Sub
