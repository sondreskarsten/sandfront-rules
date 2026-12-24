# Round 1, agent routes-de: roads and railroads on map sheets D and E

Read by eye from the scans (n190 = sheet D, n191 = sheet E) in a browser tab of my own, now closed.
Nothing was downloaded and no localStorage key was set.

## Files

- `data-raw/maps/D_paths.txt` (5 chains) and `data-raw/maps/E_paths.txt` (45 chains).
- `scratch/check_paths.R` (not committed): adjacency, land-hex and comparison checks. Result: 0 non-adjacent
  links; 1 hex that is not a land hex of `map_hexes` (D3616, see findings).
- No other file was changed. `data-raw/maps.R` does not read the new files yet.

## Printed symbols

The Terrain Key is printed on sheet A (n187, top centre, rotated). It shows six line symbols relevant here:

| Key entry | Printed as | Used in path files as |
|---|---|---|
| Road | two thin solid dark lines, about 15 to 20 px apart on the scan | `road` |
| Unfinished Road | the same double line, dashed | `unfinished_road` |
| Track | one thick grey dashed line | not traced (out of scope) |
| Railroad | continuous blue (teal over delta green) line with cross ticks | `railroad` |
| Unfinished Railroad | separate blue plus signs with gaps between them | `unfinished_railroad` |
| Major River / Minor River | see the river section | not traced |

So there are two road-like and two rail-like symbols, and I recorded each separately. Rule 8.47 (in our
words: some printed roads and railroads do not exist in September 1940; an unbuilt road counts as a track
and an unbuilt railroad is ignored) is the rule these two "unfinished" symbols belong to. The rules JSON
says nothing about how the symbols look; the key on sheet A is the only source I found.

Both unfinished symbols occur on sheet D only. On sheet E I saw neither.

## Method

- Calibrated the hex grid on printed numbers: 0101 centre at x 113 (D) and x 152 (E), y 10149; spacing
  188.2 by 161.8 px; even rows shifted 94 px. An overlay of computed hex ids was drawn over the scan and
  compared with the printed numbers in every screenshot; they agreed everywhere I looked.
- Sheet D was traced by hand from screenshots at scale 0.75 with zooms to 2.2 at every doubtful hexside,
  then re-derived with the helper below; both gave the same chains.
- Sheet E: for each screenshot I marked points along each printed line and a small page script returned
  the hex each point falls in, with a warning when the point is within about 12 px of a hex boundary.
  Every warned spot that changes the chain was then looked at in a zoom (scale 1.5 to 3).
- Coverage: the whole of both sheets was looked at in overviews (scale 0.19 to 0.3); the coast of D and
  the delta, the desert road, Cairo and the Nile valley of E at scale 0.75 to 1.2.

## Counts

| Sheet | Type | Chains | Distinct links |
|---|---|---|---|
| D | road | 1 | 38 |
| D | unfinished_road | 1 | 20 |
| D | railroad | 2 | 23 |
| D | unfinished_railroad | 1 | 16 |
| E | road | 23 | 170 |
| E | railroad | 22 | 144 |

Every road and railroad on both sheets is now one connected network per sheet, with two printed
exceptions on E: the Aboukir to Idku road stops at the river bank in E3919 (Rosetta, E4019, is on the far
bank and no crossing is printed), and the Baltim/Port Said/Ismailia roads connect to the rest only through
E3632 to E3329, which they do.

## Where lines leave the sheets

Sheet D
- Coast road: west edge at D4001 (= C4034), continuing into C4033. East edge at D3134 (= E3101).
- Unfinished railroad: west edge at D3601 (= C3634), continuing into C3633.
- Railroad: east edge at D3134 (= E3101).
- Unfinished road (Charing Cross D3612 towards Siwa): west edge at D1901 (= C1934), leaving through its
  lower left corner into C1833. The automated reading also has a link C1833 to D1901.

Sheet E
- Coast road and railroad enter at E3101.
- Road E3632 to E3733 to E3734: ends at the east map edge beside the Port Said holding box.
- Road E3632 to E3533 to E3534: ends at the east edge at the line to the Ismailia box.
- Railroad E3331 to E3433: ends at the east edge of E3433 beside the Ismailia box.
- Railroad E2632 (Bilbeis) to E2633: ends at the east edge of E2633.
- Road E2433 to E2432 and on to Cairo: starts at the east edge of E2433.
- Railroad Cairo, Heliopolis (E2031), Abassia (E2132), Almaza (E2133), E2134: ends at the east edge.
- Road Cairo E1829 to E1833: ends at the east edge at the line to the Deversoir box.
- Nile valley: railroad and west-bank road leave the south edge at E0127, the east-bank road at E0128,
  above the Ethiopia box.

## Road changing into a track

None found. Tracks join roads at several places (for example at D3516 Gerawla and E3002 El Alamein) but
no road line turns into a track line.

## Stretches not read with certainty

The printed lines often run exactly along a hexside or through a hex corner. In each case below the
chain in the file is my reading and the alternative is the other hex touching the line.

Sheet D, road
- D4001, D4002, D3903: the road runs on the D4002/D3902 hexside; upper line in D4002. Alternative D3902.
- D3805, D3806, D3707: road on the D3806/D3706 hexside; upper line in D3806. Alternative D3706.
- D3615, D3616, D3517: the road cuts the lower left of D3616, about 20 px inside. Alternative D3516.
- D3421, D3422, D3323: through the D3421/D3422/D3322 corner, then inside D3422. Alternative D3322.
- D3330, D3331, D3231: road on the D3331/D3230 hexside, both lines just inside D3331. Alternative D3230.
- D3711, D3611, D3612: the road and the unfinished railroad both cut the top corner of D3611 (about
  25 px inside); D3712 is not entered.

Sheet E, road
- E3005, E3106, E3107: road cuts the bottom corner of E3106 (13 to 20 px inside). Alternative E3006.
- E3512, E3513, E3613: the lines straddle the E3513/E3612 hexside; E3612 is sea. From E3512 to E3714 four
  parallel lines are printed, which I read as two roads side by side (the desert road and the coast road
  both running into Alexandria). They use the same hexes, so the links are the same.
- E3013, E2914, E2915: road on the E3014/E2914 hexside, slightly inside E2914. Alternative E3014.
- E2616, E2517, E2518: road on the E2617/E2517 hexside, lower line inside E2517. Alternative E2617. The
  automated reading also has E2517.
- E1925, E1926, E1826: road on the E1926/E1825 hexside, upper line inside E1926. Alternative E1825. The
  automated reading has E1825 here, so this one is a true toss-up.
- E3523, E3423, E3424, E3425, E3326: the road is a straight line that runs on the E3524/E3423 hexside
  (lower line inside E3423) and on the E3425/E3325 hexside (upper line inside E3425). Alternatives
  E3524 and E3325.
- E3624, E3625, E3526: road on the E3625/E3525 hexside. Alternative E3525.
- E3817 to E3919: three parallel lines are printed here instead of two. I cannot tell what the third
  line is; I recorded one road.
- E1330 to E1430 (Helwan): a short L-shaped double line leaves the west-bank road and reaches the Nile
  bank opposite Helwan; the east-bank road starts at Helwan. I recorded it as a road link across the
  major river. Whether it is a bridge is not printed.
- E1728 (Mena): the desert road, the road east to Cairo and the road south-east all meet at the Mena dot;
  a small V joins the last two beside the dot. All inside E1728.

Sheet E, railroad
- E3210, E3311, E3211, E3312: the line runs along the row boundary and passes through the bottom tip of
  E3311 and the top tip of E3211 (10 to 20 px each). The file has the literal sequence; a shorter
  reading is E3210, E3211, E3312.
- E3412, E3513, E3613 (Alexandria harbour spur): the last link is uncertain. The spur is clear up to the
  top of E3513; there it bends towards E3613 and is lost among the coast outline and the road lines.
- E3526, E3426, E3427 and E3427, E3328, E3329: the line runs just below the E3527/E3426 and E3428/E3328
  hexsides (about 10 px, checked at scale 3). Alternatives E3527 and E3428.
- E2725, E2624, E2625: the line dips about 10 px into E2624. Shorter reading E2725, E2625.
- E3030, E2930, E2829 (Zagazig): the Zagazig dot sits on the E2829/E2930 hexside, centre just inside
  E2829. I made E2829 the junction; the alternative is E2930.
- E1930 to E1829 (Cairo): blue lines with ticks run beside the road across the Nile between these two
  city hexes; the city block pattern is also blue, so this link is probable, not certain. The railroad
  from the west (Bir Victoria line) ends in E1829, and the line south along the west bank starts there.
- The three delta junctions E3320, E3023 and E3024 are within 10 px of a hexside; the junction hex could
  be E3420 instead of E3320.

## Findings against `map_hexes`

- D3616 is not a land hex in `map_hexes`, but the printed hex has a strip of beach and the coast road
  runs on it. Either D3616 should be a coastal land hex or the road must use D3516 instead.
- All other path hexes are land hexes after the overlap rule.

## Rivers on sheet E (observation only)

Two river symbols are printed, matching the key on sheet A:

- Major river: a blue band with a darker blue outline or core line. It is drawn as a winding band that
  follows hexsides only loosely and in places runs through the inside of a hex. This is the Nile south of
  Cairo and its two branches through the delta. Example hexside pairs: E3323/E3324, E3223/E3224,
  E2524/E2525, E2424/E2425, E1729/E1730, E1829/E1830.
- Minor river: a plain light blue band of even width with no dark line, drawn exactly on the hexsides in
  a zigzag. This is the canal network that covers most of the delta. Example hexside pairs:
  E3324/E3325, E3224/E3225, E2526/E2527, E3527/E3426, E3428/E3328, E3427/E3428, E3517/E3518.

Both kinds run along hexsides; the band widths are close (about 30 px against 23 px), so the dark
outline is what tells them apart, not the width. Most blue hexsides in the delta are of the minor kind,
so an automated reading that calls nearly all of them major river is wrong for most of the delta.
South of Cairo the Nile band often lies inside a hex (for example E0629, E0829), so assigning it to a
hexside there needs a decision.

## Comparison with the automated reading

Automated links are those of `map_routes` built from `D_edge.txt` and `E_edge.txt`.

| Sheet | Automated type | Links | Confirmed | Not confirmed |
|---|---|---|---|---|
| D | road | 48 | 45 (35 road, 10 unfinished road) | 3 |
| D | railroad | 16 | 12 (9 railroad, 3 unfinished railroad) | 4 |
| E | road | 86 | 81 | 5 |
| E | railroad | 18 | 14 | 4 |

Not confirmed, sheet D
- road C1833/D1901: off my sheets, but it is where the unfinished road leaves D, so it is probably right
  as an unfinished road.
- road D1722/D1723 and D2231/D2232: I saw only tracks there in the overviews. Not re-inspected at high
  zoom.
- railroad D2813/D2914, D2814/D2914, D3127/D3227, D3128/D3227: these are at the blue place names Bir
  Khadir and Qotifya; no railroad is printed there. Judged from the overviews, not re-inspected at high
  zoom.

Not confirmed, sheet E
- road E1825/E1826 and E1825/E1925: the hexside toss-up described above.
- road E2316/E2416 and E2317/E2416: Wadi Natrun salt marsh; no road there.
- road E3108/E3109: only the railroad uses this hexside; the road spur to Burg el Arab is E3208/E3109.
- railroad E2418/E2518: only the road uses it. railroad E2418/E2519: the line goes E2418, E2419, E2520.
- railroad E1531/E1630 and E1830/E1931: nothing printed that I could see.

What the automated reading missed: on D, 3 of 38 road links, 10 of 20 unfinished road links, 14 of 23
railroad links and 13 of 16 unfinished railroad links; on E, 89 of 170 road links and 130 of 144
railroad links. The automated reading also has no notion of the two unfinished symbols.

## What the orchestrator must do

1. Decide how `unfinished_road` and `unfinished_railroad` enter `map_routes` (a type of their own, or
   `road`/`railroad` with a `state` other than "open"). Under rule 8.47 they are not usable as road or
   railroad until built. Sheets A to C may have them too; the west end of D's unfinished railroad
   continues into C3633.
2. Apply the overlap rule when reading the files: D xx34 is E xx01 (D3134 in the D file, E3101 in the E
   file are the same hex), and D xx01 is C xx34.
3. Decide D3616 (make it a coastal land hex, or switch the road to D3516).
4. The hexside toss-ups listed above are single-hex choices that do not affect connectivity.

## Open questions

- What the third line from E3817 to E3919 is.
- Whether the road link E1330/E1430 across the Nile at Helwan is intended as a crossing.
- Whether the Aboukir road is meant to reach Rosetta (it stops at the bank in E3919).
- Whether a railroad link E1930/E1829 exists inside Cairo.
- Whether lines that leave the east and south edges of E connect to the holding boxes printed beside
  them (the boxes are joined to the map edge by thin lines in several places).
