# MSC 4

The Mojon Script Compiler 4, for MK1 (v3.1 to v5, v6) and MK2 v1. This
repository is the only source of msc4. The engines have a copy of it, with
the commit it is from in `UPSTREAM_COMMIT`, and don't change it on their own:
changes are made here, and the copies follow.

| Repository | Its copy | Brought up to date with |
| --- | --- | --- |
| [Churrera](https://github.com/mojontwins/Churrera) | `third_party/msc4` | `tools/third_party.py pull msc4` |
| [mk1v3.100](https://github.com/mojontwins/mk1v3.100) | `msc4` | `src/utils/update-msc4.sh` / `.bat` |
| [MK1_Tostadera](https://github.com/mojontwins/MK1_Tostadera) (C64) | none, as MK1v32 | `env/update-msc4.sh` / `.bat` |
| [MK1_81](https://github.com/mojontwins/MK1_81) (ZX81) | `msc4`, a submodule, and its executables in `src/utils` | `tools/update_msc4.sh` |
| [MK1v32](https://github.com/mojontwins/MK1v32) | none: only `msc4.exe`, in each game's `utils` | `env/update-msc4.sh` / `.bat` (gets this repository, builds it and copies the executable) |

## Building

With FreeBASIC 1.10.1:

```
fbc msc4.bas mtparser.bas cmdlineparser.bas mt5bitEsc.bas
```

The `.bi` files and the other `.bas` go with them (`msc4.bas` includes
`msc4v5.bas`, `msc4v3100.bas`, `msc4gb.bas`, `msc4c64.bas`, `msc4zx81.bas` and `msc4v32.bas`). The executable needs no other
file: every interpreter is built into it. After rebuilding, copy the executable to the
`utils/` of the games that use it and regenerate their interpreters and
bytecode.

The Windows executable is no longer kept here: the old `msc4.exe` predated
the MK1v6 additions below.

## Usage

```
msc4 in=script.spt v=3 target=zx|cpc interpreter=msc4i.asm text=text.bin [options]
```

| Option | What it does |
| --- | --- |
| `in=` | The script, or several separated by commas (one shared interpreter, one bytecode file each) |
| `v=3` | MK1 v3.2 |
| `v=3_100 output=c` | MK1 v3.100 (below) |
| `target=` | `zx` or `cpc`; `gb`: the Game Boy, `c64`: the Commodore 64, `zx81`: the ZX81 (below) |
| `rooms=` | Number of screens (the `ROOMS =` directive does the same) |
| `text=` | The text pool for `TEXT BOX` / `DIALOG` |
| `interpreter=` | The generated interpreter |
| `noindexed`, `fastnpant`, `jumptable` | As in MK1 v3.2 |
| `banked` | MK1v6: the interpreter reads the scripts from the RAM banks (multi-level 128K games) |
| `flags=n` | MK1v6: report flag numbers out of range (`MAX_FLAGS`) |
| `debug`, `textdebug` | Dump tokens and bytecode |

The interpreter is generated for each game: only the commands the scripts
use get code.

## MK1 v3.100

```
msc4 in=a.spt[,b.spt...] v=3_100 output=c rooms=N [options]
```

Its interpreter is part of the engine, in C (`src/dev/msc.h`), for every
target. msc4 writes the bytecode (`a.spt.bin`), `msc-scripts.h` (the scripts
and the texts as C arrays) and `msc-config.h` (what the interpreter needs).
`msc4v3100.bas` has what is its own.

| Option | What it does |
| --- | --- |
| `interpreter=`, `scripts=` | Other names for `msc-config.h` and `msc-scripts.h` |
| `textwidth=N` | Lines of N characters, whatever `TEXT WIDTH` says |
| `textres` | The texts only go to `text=`: a resource of the 128K |
| `allopcodes` | Everything the interpreter has (to test it) |

The language is v3.2's, plus:

| | |
| --- | --- |
| Sections | `TIMER ZERO` (6), `TILE PUSHED` (7), `TILE DESTROYED` (9); any with `ON` before it |
| Variables | `LEVEL`, `TIMER`, `MOVED_TILE`, `MOVED_X`, `MOVED_Y` |
| Conditions | `IF PLAYER NEAR x, y` |
| Commands | `WARP TO LEVEL l, n, x, y [, s]`, `SET FIRE ZONE`, `SET FIRE ZONE TILES`, `FLIPFLOP`, `REENTER`, `REDRAW`, `REPOSTN x, y`, `ENEMY n ON` / `OFF`, `SAFE x, y`, `MUSIC n`, `GAME ENDING` |

Some have the names of MK1v6's but other opcodes; MK1v6's own are errors here.

## The Game Boy: `v=3 target=gb`

An interpreter in RGBDS assembly, from `targets/gb.tpl`. It has v3.2's
commands: any other is an error. The template is built into the executable:
after changing it,

```
fbc tools/tpl2bi.bas
tools/tpl2bi targets/gb.tpl targets/gb.bi gb
```

and build msc4 again. `template=file` uses another template, without building.

## The Commodore 64: `v=3 target=c64`

An interpreter in 6502 assembly (ca65), for MK1 Tostadera: `msc4c64.bas`. The
language, the bytecode and the texts are v3.2's, as in ZX and CPC. MK1v6's
commands and variables are errors. `banked` is not available. Its tests are in
MK1_Tostadera (`test/run.py`), which runs the interpreter in a C64.

## Testing

`tests/compare.sh OLD NEW [scripts...]` (`compare.bat` on Windows) compiles the scripts in every mode with
two builds of msc4 and says what is different. The engines that share this
compiler rely on a change for one of them leaving the others' output as it was.

## The language

`msc4.md` (Spanish) is the language as in MK1 v3.2. The MK1 v3.2
repository has the full spec (`docs/msc4.md`, `docs/msc4-scripting.md`), and
mk1v3.100's, the one with its additions (`docs/msc4.md`).

## MK1v6 additions

Each one only adds interpreter code when a script uses it, so scripts that
don't use them compile to the same interpreter and bytecode as before.
They are documented in the MK1v6 repository's `docs/`.

| Area | Additions | Opcodes |
| --- | --- | --- |
| Multi-level (`niveles.md`) | `LEVEL` (variable), `WARP TO LEVEL l, n, x, y`, section `ENTERING LEVEL` (7), option `banked` | `0x6E`, variable `0xE5` |
| Timer (`script-v6.md`) | `TIMER` (variable, read and write), `SET TIMER v, l`, `TIMER START`, `TIMER STOP`, section `ON TIMER OFF` (6) | `0x71`-`0x73`, variable `0xE4` |
| Fire zone (`script-v6.md`) | `SET FIRE ZONE x1, y1, x2, y2`, `SET FIRE ZONE TILES ...`, and msc3's `SET_FIRE_ZONE`, `SET_FIRE_ZONE_TILES` | `0x74` |
| Flags (`script-v6.md`) | Option `flags=n` | |
| Inventory (`inventario.md`) | `IF ITEM t`, `IF SEL_ITEM t`, `SET ITEM t`, `SET ITEM s = t`, `REMOVE ITEM t`, `SLOT_SELECTED`, `ITEM_SELECTED`, section `INVENTORY FULL` (9) | conditions `0x40`, `0x41`; `0x75`-`0x77`; variables `0xE3`, `0xE2` |
| Containers, storage (`inventario.md`) | `ADD CONTAINER f, x, y` (and `ADD_CONTAINER`), `STORAGE` | `0x78`, `0x79` |
| Text and menus (`interfaz.md`) | `TEXT n` (text pool with speakers), `SPEAKER n`, `MENU $f` / `OPTION "..." [IF $g]` / `END MENU`, `REDRAW` | `0x7A`-`0x7D` |

## The ZX81: `v=3 target=zx81`

    msc4 in=script.spt v=3 target=zx81 interpreter=msc.h

For MTE MK1_81 (z88dk 1.10, 16K). It writes one header, `msc.h`, with the
interpreter, the bytecode and the texts. `msc4zx81.bas` has all of it. The
bytecode is v3.2's, but there is no index: a table has the sections which are
in the script, 3 bytes each. `rooms=` is not needed, and only one script may
be given.

It has v3.2's language, with these differences:

| | |
| --- | --- |
| Not available (errors) | `SOUND`, `TEXT` (there is `TEXT BOX`), `DIALOG`, `HIDE_HOTSPOTS`, `DONT_MAKE_FANTIES`, and MK1v6's |
| Added, as in MK1 v3.100 | Section `TILE PUSHED`, and `MOVED_TILE`, `MOVED_X`, `MOVED_Y`. `ON` before any section |
| `PX`, `PY`, `EN_X`, `EN_Y`, `IN_X`, `IN_Y` | In characters, not pixels: a tile is 4. `WARP TO` takes tiles, as always |
| `TEXT WIDTH` | 28 at most |

`msc.h` also says what the script uses (`MSC_ENTERING`, `MSC_PRESS_FIRE`,
`MSC_KILLS_ENEMY`, `MSC_WARPS`, `MSC_TEXT_WIDTH`...), so that the engine
leaves out the rest.

`msc4 v=3 target=zx81 grammar=lang.json` writes its language as JSON for
editors, as `v=3.1`'s (below), and with `directives`: what goes outside of the
sections. The Churrera '81's script editor uses it.

## MK1 v3.1 (`v=3.1` or `v=3_1`)

MK1 v3.1 was the first engine with a script. Instead of its old compiler,
msc4 compiles for it a subset of the language, with the items of that
time. Anything else is an error.

| | Available |
| --- | --- |
| Sections | `ENTERING GAME`, `ENTERING ANY`, `ENTERING SCREEN n`, `PRESS FIRE AT ANY`, `PRESS FIRE AT SCREEN n` |
| Conditions | comparisons (`=`, `<>`, `<`, `>`, `<=`, `>=`), `TRUE`, `PLAYER TOUCHES x, y`, `PLAYER IN_X x1, x2`, `PLAYER IN_Y y1, y2`, `PLAYER HAS ITEM n`, `PLAYER HASNT ITEM n`, `SLOTS FREE`, `NOT SLOTS FREE` |
| Commands | `$f = v`, `SET $f = v`, `INC`/`DEC`/`ADD`/`SUB $f, v` (the value is required), `SET TILE (x, y) = t`, `SET BEH (x, y) = b`, `SET SLOT n = m`, `ADD ITEM m`, `REMOVE ITEM m`, `WARP TO n, x, y`, `SOUND n`, `PAUSE n`, `SHOW`, `TEXT "..."`, `WIN GAME`, `GAME OVER`, `BREAK` |
| Values | numbers, flags (`$n`, `FLAG n`, aliases), `TILE AT x, y`, `BEH AT x, y`, `EMPTY`, and `NPANT`, `OPANT`, `PX`, `PY`, `KILLED`, `OBJS`, `LIFE`, `EN_T`, `EN_X`, `EN_Y`; read only: `TX`, `TY`, `TN`, `HOTSPOT`, `EN_N` |
| Options | `rooms=`, `fastnpant`, `flags=`, `debug`; not `jumptable` or `banked` |

**Items.** `item [MAX_ITEMS]` in the engine, values like flags (shown on
the HUD as tiles if the engine has `SHOW_INVENTORY`). They have nothing to do
with v3.2's `ITEM SLOT` or v6's item set, and use their own opcodes:

| Script | Opcode | What it does |
| --- | --- | --- |
| `IF PLAYER HAS ITEM n` | condition `0x48 N` | some slot holds `n` |
| `IF PLAYER HASNT ITEM n` | condition `0x49 N` | no slot holds `n` |
| `IF SLOTS FREE` | condition `0x4A` | some slot is `EMPTY` (an `ADD ITEM` would fit) |
| `IF NOT SLOTS FREE` | condition `0x4B` | no slot is `EMPTY` |
| `SET SLOT n = m` | `0x68 N M` | `item [n] = m` |
| `ADD ITEM m` | `0x69 M` | `m` in the first `EMPTY` slot; nothing if there is none |
| `REMOVE ITEM m` | `0x6A M` | the first slot holding `m` becomes `EMPTY` |

`EMPTY` is msc4's (0, or `ITEM EMPTY = n`). `REMOVE ITEM` is `0x76` (v6's)
in the other modes.

**The index** is shorter: entry 0 is `ENTERING GAME`, 1 `ENTERING ANY`, 2
`PRESS FIRE AT ANY`, 3 is not used, then `4 + 2n` `ENTERING SCREEN n` and
`5 + 2n` `PRESS FIRE AT SCREEN n`. The engine puts the entry in `script_n`
and runs the script.

**DECORATIONS.** v=3.1 takes `DECORATIONS` (or `DECOS`), lines of
`x, y, t` (x 0-14, y 0-9) and `END` (or `END DECORATIONS`): opcode 0x22,
then tile, y * 16 + x... and 0xFF, as in the other modes. Its interpreter
hands that string to the engine's `draw_decorations ()` (through
`decos_ptr`), the same routine that paints the map's decorations, and
`msc.h` defines `MSC_DECORATIONS` so the engine has it.

**The grammar.** `msc4 v=3.1 grammar=lang.json` writes the language of the
mode as JSON and compiles nothing: its sections, conditions, commands and
expressions (each one as `syntax`, with its arguments in small letters, and
`help`), and its special variables (`name`, `flag`, `writable`). Editors
(the Churrera's script editor) take their highlighting and completion from
it, so they always know what msc4 takes. Every mode with a `v=` of its own
has it, but MK1 v3.100; `v=3 grammar=lang.json` is MK1 v3.2's, with
`directives` as the ZX81's.

**The interpreter.** `v=3.1` writes one header for the engine (z88dk
1.10), `msc.h` (or `interpreter=`): the bytecode (`msc_bytecode`) and an
interpreter with only the conditions, commands and variables the script
uses. Text in `TEXT` is written in capitals (the engine's font has no small
letters); a `|` in it is a new line for the engine's printer.

    msc4 in=script.spt v=3.1 target=zx rooms=N interpreter=msc.h

It defines `MSC_SCRIPT`, `MSC_EMPTY` (the empty item), `script_n`,
`script_result` (1 `WIN GAME`, 2 `GAME OVER`) and `script_do ()`, and uses
from the engine: `flags`, `item`, `MAX_ITEMS`, `n_pant`, `o_pant`, `p_px`,
`p_py` (pixels), `p_killed`, `p_objs`, `p_life`, `hotspot_t`, `_en_t`,
`_en_x`, `_en_y`, `gpit` (`EN_N`), `map_buff`, `map_attr`, `set_cell ()`
(`gpx`, `gpy`, `_t`), `play_sfx ()` (`gpt`), `print_str ()` (`gp_gen`, `_x`,
`_y`, `_c`, at `TEXT_X`, `TEXT_Y` in `TEXT_A`) and splib2's `SPUpdateNow`.
`TX`, `TY` and `TN` are worked out when a section starts, from the middle of
the player. `WARP TO` only sets `n_pant`, `p_px` and `p_py`: the engine draws
the new screen. Labels start with `msc_`.

## MK1 v4.x (`v=4.X` or `v=4_X`)

The language of MK1 v4.0, for the ZX or the CPC:
v3.1's, with the same index, bytecode and interpreter, but **without v3.1's
items** (`PLAYER HAS ITEM`, `PLAYER HASNT ITEM`, `SLOTS FREE`, `NOT SLOTS
FREE`, `SET SLOT`, `ADD ITEM`, `REMOVE ITEM`, `EMPTY`: in v4.x the item
carried is a normal flag, the engine's `ITEM_IN_FLAG`), and with:

| Script | Opcode | What it does |
| --- | --- | --- |
| `SWAP a, b` | `0x14 A B` | flags (or variables) `a` and `b` swap their values; `SWAP 1, 5` is flags 1 and 5 too |
| `RECHARGE` | `0xE2` | `p_life = PLAYER_LIFE` |

    msc4 in=script.spt v=4.X target=zx|cpc rooms=N interpreter=msc.h

The interpreter is the same for both machines: what is machine-specific is
the engine's. It uses what v3.1's does but `item` and `MAX_ITEMS`, and
`SHOW` calls the engine's `show_now ()` (instead of splib2's `SPUpdateNow`,
which the CPC doesn't have); `RECHARGE` uses `PLAYER_LIFE`. `grammar=` also
works with `v=4.X`.

## MK1 v4.5 (`v=4.5` or `v=4_5`)

v4.x's language plus what MK1 v4.5 has. Its index has two more fixed
sections, so the screens start at 6: 0 `ENTERING GAME`, 1 `ENTERING ANY`, 2
`PRESS_FIRE AT ANY`, 3 `PLAYER GETS COIN` (also `PLAYER GOT SOMETHING`), 4
`PLAYER KILLS ENEMY`, 5 `ON ENEMY HIT` (also `ENEMY HIT`, `[ON] ENEMY
TOUCHED`: an enemy is hurting the player), 6 + 2n `ENTERING SCREEN n`, 7 + 2n
`PRESS_FIRE AT SCREEN n` (the interpreter says so: `MSC_SCREENS_AT 6`; and
`MSC_ENEMY_HIT` when there is an `ON ENEMY HIT`).

| Script | Opcode | What it does |
| --- | --- | --- |
| `SET_FIRE_ZONE x1, y1, x2, y2` | `0x74 X1 Y1 X2 Y2` | the fire zone, in pixels: `f_zone [4]`, and `f_zone_ac` (not 0 if any is) |
| `SET_FIRE_ZONE_TILES x1, y1, x2, y2` | `0x74 ...` | the same in tiles, both included (numbers only: worked out when compiling) |
| `EXTERN n` | `0xE4 N` | `do_extern_action ()`, with `n` in `gpt` (one value: not v5's two) |
| `REDRAW` | `0x7D` | `redraw_scr ()`: the screen from the map, without `ENTERING` |
| `REENTER` | `0x80` | `scr_drawn = 0xFF`: the engine draws the screen again and runs its `ENTERING` sections |
| `FLICKER` | `0x81` | `p_flicker = PLAYER_FLICKER_TIME` |
| `FLIPFLOP f` | `0x82 F` | flag `f` = 1 - flag `f` |
| `OVERRIDE COLLISION` | `0x83` | only in `ON ENEMY HIT`: `en_no_touch = 1`, the enemy doesn't hurt the player |
| `NEXT_LEVEL` | (three) | `INC NPANT, 1`, `SET PX = P_INI_X`, `SET PY = P_INI_Y` |
| `ADD FLAGS a, b`, `SUB FLAGS a, b` | `0x01`, `0x02` | as in the other modes: `INC a, $b`, `DEC a, $b` |

Its variables, besides v4.x's: `TX` and `TY` can be written (the player goes
to that tile: the interpreter compares them after the section and sets
`p_px`, `p_py`); `P_INI_X` (223) and `P_INI_Y` (222), read only, are
`PLAYER_INI_X * 16`, `PLAYER_INI_Y * 16`; `SHOW_COINS` (221), `KILL_SLOWLY`
(220), `FANTIES_MOVE` (219) and `MAKE_FANTIES` (218) are the engine's
`sc_show_coins`, `sc_kill_slowly`, `sc_fanties_move` and `sc_make_fanties`.

    msc4 in=script.spt v=4.5 target=zx|cpc rooms=N interpreter=msc.h

`grammar=` works with `v=4.5` too. The older modes are not touched: their
output is the same as before.


## MTE MK1 v5 (`v=5.X`, `v=5_X` or `v=5x`)

The language of msc3 for MTE MK1 v5 (`msc3_mk1`), compiled by msc3's own
parser (`msc4v5.bas`, `#include`d by `msc4.bas`: nothing changes to build).
`v=5` is not this: it is the other lineage's v5 (MK1v6's older modes).

    msc4 in=script.spt v=5.X rooms=N [rampage=1]

It writes what msc3 wrote, with the same bytecode, index and names, so the
engine takes it as before: `scripts.bin` (or `rampage=1`: the scripts in the
128K RAM pages), `msc-config.h` and `msc.h`. The difference is `msc.h`:
`run_script ()` is an interpreter in assembly (instead of msc3's C), with
only the conditions and commands the script uses. It is smaller (Dogmole:
447 bytes) and faster, and the game runs exactly the same.

Not available in v5 (msc3 had them, but its C didn't build with the v5
engine): `DIZZY`, `REPOSTN`, `REHASH`, `SET SAFE`, `NEXT_LEVEL`, `ENEMIES
RESTORE`, `ADD_FLOATING_OBJECT`, `ADD_CONTAINER` and the coin / kill
slowly / type 6 enemy commands. msc4 says so with an error. msc3's quirks
are kept: `>=` and `<=` after `TIMER` don't compile as one would think.
