# Round 1, agent routes-ab: roads and railroads of map sheets A and B

Files: `data-raw/maps/A_paths.txt`, `data-raw/maps/B_paths.txt` (committed), check script
`scratch/check_paths.R` (not committed). Nothing else was changed.

## Result in one paragraph

Every road and railroad printed on sheets A (scan n187) and B (n188) was traced by eye. The coast road is one
continuous chain from the west edge of A (A2802) through Benghazi, Barce, Derna and Gazala to the east edge
of B (B4934 = C4901). All traced road links form 1 connected piece (the automated reading had 20 pieces on
these two sheets). Railroads form 2 pieces, because both lines are printed starting just outside the Benghazi
hex (decision 1 below). The check script finds 0 non-adjacent links and 0 non-land hexes.

## Printed symbols (terrain key on sheet A, read from the scan)

The key shows five line symbols, not three:

| Key label | Symbol | Found on A / B |
|---|---|---|
| Road | two thin solid parallel lines | yes, both sheets |
| Unfinished Road | two thin parallel dashed lines | B only: Giovanni Berta - Martuba - coast road |
| Track | one heavy dashed line | many, out of scope |
| Railroad | blue line with cross ticks, solid | Benghazi - Soluch, Benghazi - El Abiar - Barce |
| Unfinished Railroad | blue dashed line with cross ticks | none on A or B |

The rule text agrees that there are unbuilt roads and railroads: case 8.47 says some printed railroads and
roads do not exist in September 1940, that unbuilt railroads are ignored and unbuilt roads count as tracks.
Case 8.85 names A2802 as the hex from which units leave the map and speaks of the road hex nearest the
Tripolitania box.

The path files therefore use three type words: `road`, `railroad` and `unfinished_road` (the last is new; the
orchestrator has to decide how to wire it, decision 2).

## Counts

| Sheet | Type | Chains | Links |
|---|---|---|---|
| A | road | 4 | 77 |
| A | railroad | 2 | 12 |
| B | road | 6 | 60 |
| B | unfinished_road | 1 | 12 |
| B | railroad | 1 | 7 |

A link is counted on the sheet of its lower hex id after the overlap rule (A xx34 = B xx01), so the railroad
link A4933 - A4934 (= B4901) is in the A row. Chains share hexes at junctions.

## What is on each sheet

Sheet A
- Coast road: A2802 - Nofilia A2703 - Marble Arch A2109 - Ras el Ali A2010 - El Agheila A1816 - Mersa Brega
  A2021 - Agedabia A2629 - A2929 - Ghemines A4127 - Benghazi A4827 - A5534.
- Branch: A1716 (hex west of El Agheila) - A1616 - A1517 - A1417 - A1318 (Maaten Giofer). The road ends at
  the village dot in A1318; from there only tracks go on (south to Maradah, north-east to Maaten Belcleibat).
  This is the only place on A or B where a road changes into a track.
- Railroad south: A4728 - A4628 - A4529 - A4429 - A4329 - A4229 - A4130 (Soluch), ends at the Soluch dot.
  Giardina's dot sits on the A4329/A4229 hexside.
- Railroad east: A4828 - A4829 - A4830 - A4831 - A4832 - A4933 - A4934 (El Abiar), continues on B.
- Zuetina (A2928) is joined to the coast road (A2929) by a track only.
- Everything else on A (all of the south, Antelat, Soluch, Sceleidima, Msus direction) is single heavy
  dashes, that is, tracks. The Malta inset was left out.

Sheet B
- Road enters at B5501 (= A5534, Tocra) - B5504 (Barce). At Barce it splits:
  - north: Maddalena B5605 - El Garib B5607 - El Ebia B5610 - Cyrene B5916 - Zt. Tert B5917 - El Gubba B5919;
  - south: Tecnis B5407 - Maraua B5410 - El Ghegab B5717 - El Gubba B5919.
- El Gubba B5919 - Giovanni Berta B5920 - Derna B5925 - B5628 - Tmimi B5229 - Gazala B4933 - B4934.
- Unfinished road: Giovanni Berta B5920 - B5820 - B5720 - B5620 - B5521 - along row 55 - Martuba B5526 -
  B5527 - B5627 - joins the coast road in B5628.
- Railroad: B4901 (El Abiar, = A4934) - B4902 - B5002 - B5103 - B5202 - B5303 - B5403 - B5504 (Barce). From
  about B5303 to Barce a track is printed on top of the railroad.
- The rest of B (Mechili, Msus, Charruba, Bir Tengeder, Trigh el Abd, Jalo and all of the south) is tracks.

## Where routes leave the sheets

| Route | Leaves at | Note |
|---|---|---|
| Coast road, west | A2802 | printed road ends about 14 px inside A2802, at the off-map arrow |
| Coast road, A to B | A5534 = B5501 | road runs to the right edge of the hex on A and from the left edge on B |
| Coast road, east | B4934 = C4901 | road runs to the right edge of B4934, at row 49 |
| Railroad, A to B | A4934 = B4901 | on A the line stops inside A4934 heading north-east; on B it starts at the left edge of B4901 |

No road or railroad leaves A or B to the south.

## Method

Own Chrome tab, image shown with a CSS transform, screenshots at 0.8 px per image px along every line, hex
ids read from the printed numbers in each screenshot. Hex geometry: sheet A hex 0101 centre about (210,
10140), sheet B about (143, 10159), spacing 188.2 by 161.8 px. After a first pass, every crossing that came
within about 15 px of a hex corner was looked at again at 1.6 or 2 px per image px (36 zooms). One first-pass
reading was wrong and was corrected this way (Gazala, below). The whole of both sheets was also scanned at
0.3 px per image px to tell double-line symbols from tracks. Nothing was downloaded; the tab is closed.

Rule used at corners: when a road passes through the point where three hexes meet, the chain goes straight
from the hex it comes from to the hex it goes to (they are always adjacent) and the third hex is left out.

## Stretches that could not be read with certainty

Each of these is a road running along a hexside or through a corner. The file holds the first reading.

| Where | In the file | Other reading | What is seen |
|---|---|---|---|
| A, Benghazi north-east | A4827 A4828 A4928 A4929 | A4827 A4828 A4929 (automated) or A4827 A4928 A4929 | road clips the corner of A4828 (about 40 px), then runs about 16 px inside A4928 for about 50 px along the A4828/A4928 hexside |
| A, Marble Arch | A2208 A2109 | A2208 A2209 A2109 (automated has A2208-A2209) | road passes exactly through the corner A2208/A2209/A2109 |
| A, Mersa Brega east | A2123 A2124 A2024 | A2123 A2023 A2024 | road crosses the A2123/A2124 hexside about 8 px above the corner with A2023 |
| A, El Magrun | A3629 A3729 | A3629 A3628 A3729 | road passes about 8 px east of the corner A3628/A3629/A3729 |
| A, north of Benghazi | A5231 A5332 | A5231 A5331 A5332 | road passes through the corner; A5331 is nearly all sea |
| B, west of Cyrene | B5813 B5814 B5915 (same as automated) | B5813 B5914 B5814 B5915, or B5813 B5914 B5915 | road runs along the B5914/B5814 hexside, about 10 px on the B5914 side at its west end and 12 px on the B5814 side at its east end |
| B, east of El Ebia | B5712 B5812 B5813 | B5712 B5713 B5813 | road runs about 8 to 10 px inside B5812 along the B5812/B5713 hexside |
| B, Barce south road | B5504 B5404 B5405 | B5504 B5505 B5405 (automated has B5404-B5505 as well) | road leaves B5504 about 12 px from the corner with B5505, then runs about 20 px inside B5404 |
| B, Gazala | B4932 B4832 B4933 B4934 | B4932 B4933 B4934 (automated has B4932-B4933) | road dips south of the inlet: it leaves B4932 about 6 px from the corner into B4832, turns in B4832 and enters B4933 at the corner B4832/B4833/B4933 |
| B, railroad south of Barce | B5303 B5202 B5103 | B5303 B5203 B5103 | line runs 5 to 15 px inside B5202 along the B5202/B5203 hexside |

Not a reading problem but a fact to know: both railroads are printed starting just outside the Benghazi hex
A4827. The east line's first tick is about 12 px inside A4828; the south line starts in A4728 at the hexside.
The Benghazi symbol (soldier figures) covers the corner where they would meet. The files do not contain a
railroad link into A4827.

## Comparison with the automated reading

Automated `map_routes` road and railroad links whose lower hex is on A or B, against the traced links:

| Sheet | Type | Automated | Confirmed | Not confirmed |
|---|---|---|---|---|
| A | road | 75 | 72 | 3 |
| A | railroad | 8 | 4 | 4 |
| B | road | 54 | 47 | 7 |
| B | railroad | 1 | 0 | 1 |

Not confirmed, by kind:
- Nothing printed there (9): road A0830-A0931, A1519-A1520, B1602-B1702, B3412-B3512, B4224-B4225,
  B5617-B5717; railroad A2106-A2205, A3331-A3332, B4224-B4225. (That is 6 road and 3 railroad links.)
- Railroad read beside the real line (2): A4729-A4829, A4730-A4829; the line runs along row 48.
- Corner or hexside alternates of a real road (3): A2208-A2209, B4932-B4933, B5404-B5505 (see table above).
- Wrong type (1): B5521-B5522 is unfinished road, not road.

Traced links the automated reading did not have with the right type: 5 road and 8 railroad on A, 13 road, 12
unfinished road and 7 railroad on B (45 in all). 21 of them were read as track, 1 as road (the unfinished
one), 23 not at all. The missing road links are what cut the automated coast road into pieces: for example
A2307-A2406, A2109-A2208, A4728-A4827 (the last link into Benghazi), B5502-B5503, B5610-B5611, B5924-B5925
(the link into Derna) and B4832-B4932/B4933 at Gazala.

Pieces on A and B together: automated road 20, railroad 7; traced road 1 (with or without the unfinished
road), railroad 2.

## Decisions for the orchestrator

1. Railroads at Benghazi: add links A4827-A4828 and A4827-A4728 or not. The print stops at the hexside of
   A4827; without the links the two railroads are not joined to each other or to the city.
2. `unfinished_road` is a new type word in `B_paths.txt`. Case 8.47 treats an unbuilt road as a track and
   says later scenarios list what is finished, so it probably needs its own type or a `state` other than
   "open"; `data-raw/maps.R` currently knows only road, track and railroad.
3. The ten uncertain stretches above: the file holds one reading each; say if another is wanted.
4. Track links: the automated track links that lie on a traced road or railroad (21 found) should be dropped
   or kept only where a track is really printed alongside (Benghazi - Benina - El Abiar, Benghazi - Soluch,
   B5303 - Barce). Tracks were not traced this round.
5. Place names seen on the sheets and not in `locations` for A and B (not checked further): Tocra B5501,
   Barce B5504, Maddalena B5605, El Garib B5607, El Ebia B5610, Tecnis B5407, Maraua B5410, El Ghegab B5717,
   Cyrene B5916, Zt. Tert B5917, El Gubba B5919, Giovanni Berta B5920, Martuba B5526, Tmimi B5229, Gazala
   B4933, El Abiar A4934/B4901, Giardina A4329/A4229, Ghemines A4127, El Magrun A3729, Maaten Giofer A1318.
   The hex given is where the dot is printed.

## Check script

`scratch/check_paths.R`, run from the repo root with `R_LIBS=<lib>`: reads both path files, applies the
overlap rule, tests adjacency of every consecutive pair with the neighbour formula of the brief, tests every
hex against the land hexes of `map_hexes`, counts chains and links, compares with `map_routes` and counts
connected pieces. Last run: 0 non-adjacent, 0 non-land.
