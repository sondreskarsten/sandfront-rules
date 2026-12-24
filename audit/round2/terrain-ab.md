# Round 2, agent `terrain-ab`: sheets A and B re-read by eye against the printed key

Branch `round2/terrain-ab`, base 47c1955. Only new files; nothing existing was edited.

## 1. What I did

- Read BRIEF.md, HARNESS.md, `audit/round1/key.md`, `data-raw/maps.R`, `A_hex.txt`, `B_hex.txt`.
- Opened n187 (A) and n188 (B) in my own Chrome tab (closed at the end; nothing downloaded; no
  localStorage written). Drew crops of the loaded image onto a canvas with computed hex numbers overlaid
  and took screenshots. Looked at the printed key itself (mountain, heavy vegetation, swamp, village,
  oasis swatches) before finishing.
- Calibration (hex centre = x0 + dx*(yy-1) + 94 on even xx, y0 - 161.8*(xx-1)): A x0 211, y0 10135,
  dx 188.2; B x0 150, y0 10152, dx 188.7. Checked against printed numbers at four corners of each sheet.
- For every hex, counted pixels by nearest reference colour inside the hex (core, rough, cream, desert,
  sea ...). Used the counts only to find candidates and to state shares; every decision below was made
  from a screenshot.
- Check on the geometry: my dot positions agree with the printed "Summary of important locations"
  (`locations`) for all 13 A/B entries (El Agheila A1816, Marble Arch A2109, Agadabia A2629, Jalo B0513,
  Mechili B4921, Derna B5925 ...).

## 2. Counts

| Item | A | B |
|---|---|---|
| Hexes coded m/M visited | 28 | 80 (72 m, 8 M) |
| kept mountain | 27 | 72 |
| changed | 1 to heavy vegetation (A5232) | 2 to heavy vegetation (B5501, B5602); 6 to rough (B6118; B5827, B5908, B5909, B6011, B6120 with `?`) |
| mountain added (core the reading missed) | 4 (A1023; A0819, A1119, A1421 with `?`) | 5 (B5101, B5207, B5304, B5609, B5721) + B5416 `?` |
| v/V cells visited | 29: 27 desert, 2 heavy vegetation | 26: all desert |
| heavy vegetation hexes | 4 (A5131, A5231, A5232, A5333) | 2 sure (B5501, B5602), 1 unsure (B5601), a tip in B5703 |
| swamp | 0 | 1 (B5230) |
| sea/land changes | 0 | B5101 (never read), B5703 `?`, B5804 `?` |
| places | 30 dots: 28 village, 2 bir; 0 oasis | 34 dots: 32 village, 2 bir; 1 oasis |
| lines in fix file | 8 | 18 |

## 3. Mountain

Test used (key.md section 7, and the key swatch): dark olive core inside a lighter rim = mountain; a
band along hexsides breaking into speckle = slope/ridge ink.

**A, kept (27).** A0623, 0624, 0721-0725, 0820-0824, 0919, 0921, 0922, 1120, 1122, 1123, 1220, 1320,
1420, 4932, 4934, 5032, 5033, 5134, 5334. All show the two-tone blob. Core share of the hex below 40%:
A0919 27, A0725 39, A1122 35, A1123 35, A1220 31, A1320 37, A1420 31, A4932 36, A4934 28 (the rest
41-98).

**A, added.** Same two-tone blob, coded otherwise: A1023 (c, core 31%), A0819 (c, 23%), A1119 (c, 23%),
A1421 (r, 20%). The last three carry `?` only because the core is under a quarter of the hex; the print
itself is clear.

**A, not mountain although dark ink is present** (slope bands, left as coded): A1021, 1025, 1121, 1125,
1221, 1224, 1323, 1324, 1422, 1534, 1629, 1720, 1721, 1723, 1821, 1822, 1922, 2033, 2134, 2227, 2328,
2429, 2527, 2529, 2729, 2828, 3534, 3734. A0619 and A0620 (r) are the flat rough tone, no core.

**B, kept (72).** Every lower-case `m`. All lie inside the continuous dark core of the Jebel Akhdar;
core share 38-100% (lowest: B5919 38, B5607 41, B5619 41, B5518 42).

**B, added.** B5207 (r, core 49%), B5304 (r, 44%), B5609 (r, 44%), B5721 (r, 40%): the core area runs
into them. B5101 (coded `.`, core 44%) is a full printed hex with number; see section 6.

**B, the eight `M` hexes.** None is a mountain blob.
- B5501, B5602: green stippled heavy vegetation (section 5).
- B6118: rough tone with a slope band along its south hexsides.
- B5827, B5908, B5909, B6011, B6120: mostly sea; the land strip is covered by a dark band that
  zigzags along the hexsides and breaks into speckle (slope ink). The ground showing between the
  speckle is the rough tone. Written as `rough ?`.

**B, other dark ink that is slope/ridge band, left as coded:** the north coast chain B5907, 5911, 6012,
6113-6117, 6119, 6020-6022, 5923, 5825, 5826, 5726-5730; B5705/5706, 5805; the rings and chains in rows
8-24, columns 1-10; B3401-3901 column 1; B4832; B5329-5628.

## 4. `v` cells

All are flat mustard with an irregular edge = desert, except A5131 and A5231 (heavy vegetation). No fix
lines are needed for the desert ones. Desert share where the hex is cut by the desert edge (others are
60% or more):

| Hex | share | Hex | share | Hex | share |
|---|---|---|---|---|---|
| A1126 | ~50 | A1331 | ~45 | A1433 | ~35 |
| A1134 | ~45 | A1334 | ~40 | B0406 | 42 |
| A1225 | ~35 | A1427 | ~45 | B0407 | 39 |
| A1330 | ~50 | A1428 | ~47 | B0707 | 38 |
| A1429 | ~30 | A1432 | ~40 | B0811 | 38, B0812 34 |

B0513 was `v` only because of the palm symbol; the hex is solid desert.

## 5. Heavy vegetation and swamp

- **A5131, A5231, A5232, A5333 confirmed**: stippled yellow-green blobs with green specks, 40-50% of
  each hex, against a grey escarpment band. A5232 was `m`, A5333 was `c`.
- **B5501 and B5602: heavy vegetation.** Green stippled patch with darker green specks (about
  136,155,70 and 105,133,55; greener than on sheet A, same stipple). It fills the land of B5501 (Tocra)
  and about 45% of B5602. It also covers most of the narrow land strip of B5601 (coded C; `?`) and ends
  in the land corner of B5703.
- **Conflict between sheets:** B5501 is the same hex as A5534. On sheet A that hex shows a flat mustard
  blob (204,167,33), no stipple and no green; the dot printed on it is green. On sheet B it is green
  stipple. A5534 is left as desert in the A file; B5501 is heavy vegetation in the B fix. One of the
  two has to win.
- Colour scan of both sheets (yellow-green and green filters per hex) found nothing else. Other hits
  were the printed charts and key on A, and green lettering on mustard on B.
- **B5230: swamp.** The land part of the hex (about a quarter; the rest is sea) carries short green
  horizontal dashes in rows and a comb tuft, which is the key's Swamp symbol. Coded C (clear). The road
  and the Tmimi dot are in B5229.

## 6. Sea and land

- No hex of a traced road or railroad is coded `s` or `.` on A or B.
- A: no change. Checked A1815, A2223, A2705, A4526, A4928, A5634 (land slivers exist) and A2020, A2210,
  A2803, A3726, A4726, A4826, A5734 (sea, with lettering or an arrow).
- **B5101** is coded `.` but is a complete printed hex with a mountain core. It is the same hex as
  A5134 (mountain), so the package result does not change while A wins the overlap.
- **B5703** (coded s): the coast cuts its south-east corner, about 8% land, holding the tip of the
  heavy vegetation and a stretch of the dashed track. B5602 touches B5703 but not B5704.
- **B5804** (coded s): about 4% land in the south-east corner; the dashed track from B5704 to Tolmeta
  (B5805) runs through or along it. B5704 does not touch B5805.
- Even rows of B have no column 34 (half hex off the sheet edge): `.` is right.
- All-sea hexes coded land: none. B6120 and B5827 are 86% and 80% sea but have a land strip.

## 7. Places

Files `A_places.txt` (30 lines) and `B_places.txt` (35 lines). The only palm symbol on either sheet is
Jalo, B0513. Hex placement is by the dot centre.

Borderline dots (centre within about 17 px of a hexside; dot radius about 15 px):

| Written | Other reading | Note |
|---|---|---|
| A1816 El Agheila | A1716 / A1717 | at the vertex; `locations` says 1816 |
| A2109 Marble Arch | A2209 | `locations` says 2109 |
| A2332 Belindah | A2231 / A2232 | 15 px inside 2332 |
| A4127 Ghemines | A4027 | 13 px inside 4127 |
| A4329 Giardina | A4229 | 10 px inside 4329 |
| B4004 Msus | B4005 | 17 px inside 4004; the name lies in 4005 |

Names I am not sure of:

| Written | Other reading |
|---|---|
| A4830 Er Regina | Er Regima (round 1 read it so) |
| B5717 El Ghegab | El Ohegab; a track dash crosses the first letter |
| B5407 Teonis | Tecnis |
| A1829 El Gtafia | as read |
| B3406 Bir | the print has only the word "Bir" |

No name printed: A2005 (dot at a track junction), A5534 (same hex as B5501 Tocra; the name is on sheet
B only). A4934 "El Abiar" and B4901 "el-Abiar" are the same hex, printed on both sheets.

Not a dot: a 10 px blue speck in B5125.

## 8. Other printed symbols (task item 6)

| Symbol | Hex | In data? |
|---|---|---|
| Port anchor | A2703 Nofilia, A2010 Ras el Ali, A2928 Zuetina, A4827 Benghazi, B5925 Derna | all five are `port` in `locations` |
| Training area, "AXIS" | A4827 | not in `map_hexes` |
| Sea arrow and a boxed panel | arrow at A2803, box about A2903-A3104 (title starts "Tr") | off-map box, not read |
| "Derna Holding Box" | sea, about B6026-B6129 | not a hex |
| Lake, airfield, flying boat signs | none found in land hexes of A or B | |
| Sea inlet with a salt marsh patch | B5032, B5033, B4933 (Gazala) | coded C, A, c |

Flat mustard patches beside mountain core, desert by the key colour: B5416 (29% mustard, 31% core,
coded d; fix says `mountain ?`), fringes in B5518, B5618, B5619, B5626, and A5534. The same mustard
edges the slope bands at B5329-B5628 and B5826.

## 9. Uncertain hexes, both readings

| Hex | Coded | Written | Other reading | Why |
|---|---|---|---|---|
| A0819 | clear | mountain ? | clear | core 23% |
| A1119 | clear | mountain ? | clear | core 23% |
| A1421 | rough | mountain ? | rough | core 20% |
| A5534 | desert | (unchanged) | heavy vegetation | sheet B prints the hex as heavy vegetation |
| B5416 | desert | mountain ? | desert | core 31%, mustard 29% |
| B5601 | clear | heavy vegetation ? | clear | land is a thin strip, mostly green |
| B5703 | sea | clear ? | heavy vegetation / sea | 8% land |
| B5804 | sea | clear ? | sea | 4% land |
| B5827, B5908, B5909, B6011, B6120 | mountain | rough ? | clear; mountain | land strip under slope ink |

## 10. Limits

- Places were found by a sweep at about 0.37 screen px per image px plus a teal colour scan. The scan
  misses dots under dark ink, so in dark areas the sweep is the only net. The Jebel Akhdar (B rows
  49-61) and A rows 43-56 were swept at twice that zoom.
- Rough and clear were not re-read, except where a mountain hex was involved.
- Tracks were not traced. Only the two coast stretches in section 6 were looked at.

## 11. For the orchestrator

1. `hex_codes` in `data-raw/maps.R` needs heavy vegetation and swamp; apply `*_terrain_fix.txt` over
   the file reading (strip a trailing ` ?`). B5703 and B5804 turn sea into land and B5101 adds a hex.
2. Read `*_places.txt` into `place`/`name` of `map_hexes` (`<hex> <kind> <name>`, name may hold spaces,
   `-` = none). A column 34 and B column 01 are the same hexes: A4934/B4901, A5534/B5501.
3. Decide: A5534/B5501 desert or heavy vegetation; whether a core under a quarter of the hex makes it
   mountain; the terrain of coast strips under slope ink; B5416; whether B5703/B5804 are playable land.

## Orchestrator note: the half hexes at the right edge of sheet A

Even rows of sheet A have a column 34 in `A_hex.txt`: the half hex at the edge of the paper, read as clear in 27 of 28
rows. The joined map took it for the first column of sheet B, which gave a stripe of clear hexes along the seam (18 hexes
differed from the reading of sheet B). `maps.R` now drops column 34 in even rows, so sheet B gives those hexes, as sheets
B to E already did.
