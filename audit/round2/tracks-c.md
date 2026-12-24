# tracks-c: tracks of map sheet C traced by eye

Source: scan image n189 (sheet C), read in the browser only (screenshots at scale 0.6 to 2 and
canvas pixel scans of the loaded image). Nothing was downloaded; no localStorage key was set; my
tab is closed.

## Result

- `data-raw/maps/C_tracks.txt`: 40 chains, 465 links (463 distinct), 442 distinct hexes.
- The two repeated links are stretches that two chains share on the map: C3010-C3111 and
  C3028-C3029.
- `scratch/check_tracks.R` (not committed): 0 badly formed ids, 0 non-adjacent links, 0 hexes
  that are not land hexes of `map_hexes` after the overlap rule.
- Connected pieces: tracks alone 3 (one of 438 hexes, plus C4520-C4419 and C4033-C3934, which
  both hang on a round 1 road). Tracks together with the round 1 traced roads, dashed roads and
  railroad (`C_paths.txt`): 1 piece of 510 hexes.
- Rows 30-49 and rows 01-29 are both complete. A final sweep of the whole sheet with my chains
  drawn over the scan found no printed track without a chain.

`data-raw/maps.R` does not read `X_tracks.txt` yet (it still builds tracks from the scanned
edges with route codes t and c). Reading the word `track` from this file is for the orchestrator.

## Where tracks leave the sheet

West edge (B xx34 = C xx01):

| hex | what |
|---|---|
| C4501 (= B4534) | the east-west track to C4506 and the south-east branch to C4107 both start here |
| C4301 (= B4334) | the long track to Giarabub starts here |
| C3901 (= B3934) | the track from Acroma via Bir Hacheim leaves here, heading south-west towards B3833 |
| C1201 | track from the B side (comes in from about B1233) |
| C1101 (= B1134) | Giarabub - Siwa southern track enters |
| C0901 | track from the B side (comes in from about B1033) |

A V-shaped piece of track touches only C3101 (= B3134): it comes in from the B3233 side and
leaves towards B3033. It has no link inside C, so no chain is written. Whoever traces B should
carry it.

East edge (C xx34 = D xx01): C3934 (= D3901), C3634 (= D3601), C3534 (= D3501), C2934 (= D2901),
C2134 (= D2101), C0534 (= D0501), C0134 (= D0101).

C3634 is not printed (even rows are printed to column 33); the line reaches the grid edge of
C3633. I wrote C3633 C3634 as round 1 did for its roads. Decision for the orchestrator.

South edge: C0107. The track from El Meseeca (C0707) runs straight south through the sand sea
and off the bottom edge of the sheet.

## Dead ends

- C4520-C4419: starts at the top vertex of C4520 on the coast, with nothing printed in C4620,
  and ends on the coast road in C4419. One link.
- C4033-C3934: starts where the solid road ends at the grid edge in C4033.
- No track ends in open country. Every other end is a junction, a named place, a traced road or
  a sheet edge. The track C3029 ... C0527 ends on the Siwa dashed road in C0527.

## Places on the tracks

Acroma C4704; Knightsbridge C4303; Bir Hacheim C4102; Bir el Gubi C4108; El Adem (dot on the
C4507/C4508 side); Sidi Rezegh C4409; Gambut C4414; Mersa Gobes C4716; Mersa Lucah C4717; Sidi
Azeiz C4218; Fort Capuzzo C4020; Emr Eivallis C4122; Halfaya Pass track from C3922; Sidi
Suleiman C3721; Gabr Saleh C3714; Libyan Omar C3617; Sidi Omar C3618; Bir el Sheferzen C3419;
Buq Buq (dot on the C3926/C3927 side); Sofafi C3427; Bir Emba C3630; El Cuasc C3111; El Hamra
C3125; Fort Maddalena C3019; Bir el esc Scegga C3020; Bir Khamsa C3029; El Grein (dot on the
C1715/C1716 side); Ain Melfa C1118; Giarabub (dot on the C1014/C1015 side); Bir Bu Salama C0812;
El Meseeca C0805; El Qaqa C0716; El Al Thed C0224; Siwa C0127.

Tracks run in the same hexes as the railroad along C4313-C4316 and C4218-C4020-C3821.

## Uncertain stretches

In each row the file holds the first reading; the second is the alternative.

| in the file | alternative | note |
|---|---|---|
| C4615 C4516 | C4615 C4616 C4516 | line passes through the vertex |
| C3626 C3527 | C3626 C3627 C3527 | through the vertex; C3627 hardly touched |
| C3128 C3028 C3029 | C3128 C3129 C3029 | line just below the C3129/C3028 side by pixel scan |
| C3111 C3011 C3012 | C3111 C3112 C3012 | line on or just below the C3011/C3112 side |
| C0622 C0523 C0524 | C0622 C0623 C0524 | pixel scan |
| C0422 C0323 C0324 | C0422 C0423 C0324 | scale 2 view |
| C1103 C1003 C1004 | C1103 C1104 C1004 | line on or just below the C1104/C1003 side |
| C1005 C0906 C0907 | C1005 C1006 C0907 | pixel scan favours C0906 |
| C0902 C0802 C0803 | C0902 C0903 C0803 | pixel scan favours C0802 |
| C0805 C0706 C0707 | C0805 C0806 C0707 | pixel scan favours C0706 |
| C2318 C2218 C2217 | C2318 C2217 (direct) | the line clips a corner of C2218, about 70 px |
| C0915 C0815 C0716 | C0915 C0815 C0816 C0716 | line runs just west of the C0815/C0816 side and leaves C0815 near its bottom vertex |
| C4211 C4111, C4017 C3917, C4111 C4011 C4012 | neighbour across the vertex | line passes close to a vertex |
| chain start C4508 | C4507 | El Adem dot sits on the shared side |
| chain start C3926 | C3927 | Buq Buq dot sits on the shared side |
| C1014 at Giarabub, C1715 at El Grein | C1015, C1716 | dot on the shared side |

Long runs that hug a vertical hex side. The pixel scan put the line 12 to 38 px west of the side
in every one, so the file holds the western hex; the alternative is the hex to the east:
C3010 (C3011), C2512, C2013, C2006, C2803, C1515, C1315, C1818, C1418, C1218, C1824, C1424,
C0925, C0507, C0307, C0107, C3530, C3229, C3304.

## Comparison with the automated reading

432 distinct automated track links (route codes t and c in `C_edge.txt`).

- Confirmed: 401.
- On a round 1 traced road, dashed road or railroad, not a separate track: 13.
- Not printed as a track: 18.
  - Frontier wire: C0419-C0520, C0519-C0619, C2819-C2820, C2819-C2920, C2920-C3020 (the wire runs
    beside the Fort Maddalena track).
  - Lettering: C2007-C2008, C2012-C2112 ("LIBYA"); C2027-C2128, C2029-C2129 ("EGYPT");
    C0809-C0810 (track name label and rough ground).
  - Escarpment: C3624-C3724.
  - Coast: C4520-C4620, C4619-C4620, C4715-C4716, C4717-C4718, C4718-C4719.
  - C0716-C0816 and C0815-C0816: the automated reading took Giarabub - El Qaqa through C0816;
    the line stays in C0815 (see the table above).
- Missed by the automated reading: 62 of my 463 distinct links.

## Decisions needed

1. Add reading of `C_tracks.txt` (word `track`) to `data-raw/maps.R`.
2. C3634 is not a printed hex: keep the link C3633-C3634 as the crossing to D3601, or drop it.
3. The V-shaped track touching C3101 belongs to sheet B's trace.
