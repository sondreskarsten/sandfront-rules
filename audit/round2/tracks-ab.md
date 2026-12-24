# Round 2, agent tracks-ab: tracks of map sheets A and B

Files: `data-raw/maps/A_tracks.txt`, `data-raw/maps/B_tracks.txt` (committed). Scratch, not committed:
`scratch/check_tracks.R`, `scratch/A_notes.txt`, `scratch/B_notes.txt` (the traced points), `scratch/trace.py`,
`scratch/build.py`, `scratch/tidy.py`. No other file was changed. The browser tab is closed, nothing was
downloaded, no localStorage key was set.

## Result

Every track (single heavy dashed line) printed on sheets A (n187) and B (n188) was traced by eye, whole sheets,
all rows. Nothing remains untraced. The Malta inset and the printed key were skipped.

| Sheet | Chains | Links |
|---|---|---|
| A | 70 | 299 |
| B | 115 | 514 |

A link is counted on the sheet of its lower hex id after the overlap rule. Chains run from junction to
junction (or to an end) and share hexes at junctions. `scratch/check_tracks.R`: 0 non-adjacent pairs.
Two track hexes are not land in `map_hexes`: B5804 and B5703 (finding 1).

Connected pieces on A and B:

| | Pieces |
|---|---|
| Automated track links alone | 68 |
| Automated tracks + traced roads and railroads | 50 |
| Traced tracks alone | 7 |
| Traced tracks + traced roads and railroads | 2 |

The 2 pieces are the main network (881 hexes) and one short track on the B/C overlap column
(C1101 = B1134, B1133, B1033, C0901 = B0934) that enters and leaves at the east edge of B.

## Method

Own Chrome tab, scan shown with a CSS transform. Every part of both sheets that holds land was looked at in
screenshots at 0.5 screen px per image px (27 tiles on B, 18 on A; hex numbers readable), the Benghazi plain
and all of B north of row 49 again at 0.8, and about 45 places at 1.0 to 1.2 (junctions, sheet edges, every
stretch flagged as close to a hexside). For each track I wrote down points along the printed line in the
screenshot and turned the points into hexes with the hex grid (nearest hex centre); the grid was fixed on
printed hex numbers in each corner of each sheet and the printed numbers were read in every screenshot.

Calibration (differs from round 1): the printed number sits level with the hex centre and about 61 px left of
it. Hex 0101 centre: sheet A about (212, 10156), sheet B about (150, 10155); spacing 188.2 by 161.8 px. Round 1
gave A (210, 10140), which is 16 px too high.

Corner rule: a hex the line clips for less than 30 px between two hexes that are themselves adjacent is left
out. Even rows have 33 printed hexes; the hex east of A xx33 on an even row is B xx01, and the hex west of
B xx01 on an even row is A xx33. The files write A xx34 (odd rows) with the A number, as printed, and cross
to the neighbour sheet's letter only where the hex is not printed on the sheet (for example `A2633 B2601`).

## Findings

1. Tolmeta coast track runs through two hexes that `map_hexes` has as sea. Tolmeta B5805 - B5804 - B5704 -
   B5703 - B5602 - B5601 - Tocra B5501. In B5804 and B5703 the track lies on the coastal strip, up to about
   16 px inside the hex, for about 105 px each. B5805/B5704 and B5704/B5602 are not adjacent, so there is no
   reading that avoids them without leaving the print: the nearest all-land alternative is B5805 B5705 B5704
   B5603 B5602 (the line never enters B5705 or B5603; it passes 17 to 20 px from them). The file holds the
   printed reading. Decision 1.
2. Tracks that end without a junction or a place symbol:
   - B5630: track from the coast road in B5628 through B5629 ends at the coast in B5630; no dot seen.
   - B5805: the Tolmeta track runs about 40 px past the Tolmeta dot and stops (same hex).
   - A1911: the track from A2005 ends about 20 px short of the coast road, inside the road hex A1911.
   - A2429: the track from El Gtafia (A1829) ends in the road hex A2429, about 70 px east of the road.
   Tracks ending at a dot: Zuetina A2928, Carcura A3727, Bomba B5331, El Hamia B6012, Apollonia B6117.
3. Tracks printed beside another line symbol (19 links lie on traced road, railroad or unfinished road links):
   Benghazi - Benina - Er Regina - El Abiar (A4827 to A4934, under the railroad); Benghazi - A4429 beside the
   south railroad (leaves it in A4429 and runs east along row 44); Barce B5504 - B5403 - B5303 - B5202 beside
   the railroad, then on to El Abiar by B5102, B5001, A5033; Giovanni Berta B5920 - B5820 - B5721 - B5620 -
   B5521 beside the unfinished road (separate heavy single dashes are printed); B5523 - B5524 crossing it;
   A1816 - A1717 (track leaving El Agheila).
4. Places where a road becomes or meets tracks, read on the way (dot hex): Maaten Giofer A1318, Maradah A0817,
   Maaten Belcleibat A1520, Bir es Suera A1622 (dot is off the track; the track junction is in A1523),
   Bir el Ginn A1825, El Gtafia A1829, El Hosaiet A2032, Belindah A2332, Agedabia A2629, Beda Fomm A3331,
   Antelat A3233, Sceleidima A3933, Soluch A4130, Giardina A4329, Sidi Brabrin A4232, Carcura A3727,
   Augila B0707, El Ergh B0712, Jalo B0513, Giuf el-Matar B2602, Saunu B3002, Maaten el-Grara B3209,
   Ben Gania B3715, Msus B4004 (dot is 15 px west of the B4004/B4005 hexside; the name covers 4005),
   Bir Tengeder B4223, Rotunda Segnali B4432, Mechili B4921, Charruba B4810, Chaulan B5518.

## Where tracks leave the sheets

| Edge | Hex | Track |
|---|---|---|
| A south | A0112, A0117, A0127, A0131 | four tracks run to the bottom of row 01 |
| A west | A2301 | track from A2005 ends at the left side of A2301 |
| B south | B0111, B0114, B0117 | three tracks from the Jalo / El Ergh area |
| B east | B0934 (= C0901) and B1134 (= C1101) | the short edge track, both ends |
| B east | B1233 to C1201 | track from B1430 |
| B east | B3134 (= C3101) | corner of the track B2933 - B3033 - B3134 - B3233 (touches the edge, turns back) |
| B east | B3934 (= C3901) | track from B3333 north |
| B east | B4334 (= C4301) | from Rotunda Segnali; ends on the B4334 side toward C4201 |
| B east | B4534 (= C4501) | from Rotunda Segnali north-east |

A to B, all seen on both sheets and consistent: A0433/B0401, A1934 (= B1901) and A1834 = B1801 (the El
Hosaiet - Augila track), A2134 (= B2101), A2633/B2601, A3033/B3001, A3134 (= B3101), Antelat A3233 with
B3201 and A3334 (= B3301), the north-south track along the overlap column A3334 - A3433 - A3534 - A3633 -
A3734 - A3833 - A3934, A3934 (= B3901), A4134 (= B4101), A4334 (= B4301), A4934 (= B4901) with A4833 and
A5033, A5033/B5001. No track leaves A or B to the north.

## Stretches the print does not settle (file holds the first reading)

| Where | In the file | Alternative | What is seen |
|---|---|---|---|
| A, west of El Gtafia | A1728 A1828 A1829 | A1728 A1729 A1829 | line on the A1828/A1729 hexside, within 5 px |
| A, Ghemines - Soluch - east | A4127 ... A4134 along row 41 | row 40 hexes A4028 to A4031 | line runs 53 px below the row 41 centres and clips the top of each row 40 hex for 10 to 26 px |
| A, north of Zuetina road junction | A2930 A3030 A3031 | A2930 A2931 A3031 | about 10 px inside A3030 along the A3030/A2931 hexside |
| A, Maaten Giofer - Belcleibat | A1418 A1419 A1520 | A1418 A1519 A1520 | at most 14 px inside A1419 |
| A, track to A2504 | A2003 A2104 A2203 | A2003 A2103 A2203 | at most 15 px inside A2104 |
| A, east of Sceleidima | A3934 A3833 A3734 | automated had A3933 - A3833 | line passes through the printed number 3934 |
| B, Maraua south-east | B5112 B5012 B4912 | B5112 B5011 B4912 | exactly on the B5011/B5012 hexside (a wadi is printed there too) |
| B, El Gubba south | B5819 B5720 B5619 | B5819 B5719 B5619 (automated) | on the B5719/B5720 hexside, crossing it from west to east half way |
| B, Giovanni Berta south | B5521 B5420 B5321 | B5521 B5421 B5321 | up to 13 px on the B5420 side for two thirds of the side, then crosses |
| B, El Gubba line | B5520 B5419 B5320 | B5520 B5420 B5320 | about 17 px inside B5419 |
| B, Martuba south | B5425 B5325 B5225 | B5425 B5326 B5225 | about 14 px inside B5325 |
| B, B5423 south | B5323 B5222 B5123 | B5323 B5223 B5123 | about 20 px inside B5222 |
| B, B2919 north | B2919 B3018 B3119 | B2919 B3019 B3119 | about 5 px inside B3018 |
| B, B2130 north | B2130 B2229 B2330 | B2130 B2230 B2330 | 10 to 18 px inside B2229 |
| B, north of B4817 | B4817 B4917 B5017 | B4817 B4918 B5017 | about 17 px inside B4917 |
| B, east of Mechili | junction in B5023 | junction in B4924 | junction of the east and south-east tracks is near the corner B4923/B5023/B4924 |
| B, El Ergh curve | B0912 B0913 B1013 | none adjacent | at most 12 px inside B0913 for about 110 px |
| B, north of Mechili | arc B5217 B5218 B5119 B5019 B5020 B5021 | may stop at the B5120 - B5020 track in B5020 | dashes are seen to the middle of B5021; whether they reach the B5022 - B5021 track is not clear |
| B, Tolmeta | see finding 1 | | |

## Comparison with the automated reading

Automated `map_routes` track links whose lower hex is on A or B:

| Sheet | Automated | Confirmed | Not confirmed | Traced links the automated reading did not have |
|---|---|---|---|---|
| A | 230 | 226 | 4 | 73 |
| B | 410 | 390 | 20 | 124 |

Not confirmed:
- Nothing printed, coastline read as track (14): B5825-B5826, B5826-B5827, B5907-B5908, B5908-B5909,
  B5909-B5910, B5910-B5911, B6020-B6120, B6021-B6022, B6113-B6114, B6114-B6115, B6115-B6116, B6116-B6117,
  B6118-B6119, B6119-B6120. Row 61 was looked at only at 0.5; rows 58 and 59 at 0.8.
- Hexside or corner alternates of a real track (10): A3833-A3933, A4028-A4029, A4132-A4231, A4429-A4530,
  B3411-B3512, B4923-B4924, B5403-B5404, B5418-B5419, B5617-B5718, B5719-B5819.
The missing links are what cut the automated network up: sheet edges (all A/B crossings), every junction
with a road, and long runs such as Maradah - Maaten Giofer, the Trigh el Abd east of Maaten el-Grara,
Tocra - Tolmeta, El Hamia - Cyrene, Apollonia - Cyrene, Cyrene - El Ghegab - Chaulan, Derna - B5524 - Mechili.

## Decisions for the orchestrator

1. B5804 and B5703: make them (coastal) land, or accept the all-land detour B5805 B5705 B5704 B5603 B5602,
   or drop Tolmeta's track. `data-raw/maps.R` as it stands would drop links into non-land hexes.
2. `data-raw/maps.R` does not read `*_tracks.txt` yet (word `track`). When it does, the automated t/c codes
   for A and B should be dropped; 24 automated links are not in the traced files.
3. The uncertain stretches above: say if another reading is wanted.
4. Hexes named in the B file with letter A or C (A xx33 on even rows, C xx01 on even rows) are hexes not
   printed as whole hexes on sheet B; the reader has to accept mixed letters in one chain.
5. The scan calibration in the brief for sheet A (y of hex 0101) is 16 px off; see Method.
