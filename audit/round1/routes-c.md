# routes-c, round 1: roads and railroads on map sheet C (scan n189)

## What was done
Sheet C was read by eye in my own Chrome tab (now closed; nothing downloaded, no localStorage used) with the
image repositioned by CSS at scales 0.25 (whole-sheet survey, 8 views), 0.5-0.75 (tracing) and 1.0-2.0 (every
junction and every doubtful hexside). Hex geometry was calibrated on printed numbers (0101 centre near
x 112, y 10140; 188.2 px per column, 161.8 px per row, even rows +94 px) and every hex in the chains was
matched to its printed number in a screenshot. Each crossing from one hex to the next was decided from where
the line cuts the hexside, not from hex centres.

Deliverables: `data-raw/maps/C_paths.txt` (committed), `scratch/check_paths.R` (not committed), this report.

Sheet C is not what the task text describes: it has no Derna and no north-western hills. It runs from just west
of Tobruk (C4807) east to Sidi Barrani (C4131) and south to Siwa (C0127). The printed columns are 01-34 in odd
rows and 01-33 in even rows (the even-row column 34 falls off the paper).

## Symbols found
The rules data has no description of the map symbols (section 8 only says what roads, tracks and railroads do;
case 8.x on unbuilt roads/railroads says some printed ones do not exist in September 1940, unbuilt railroads
are ignored and unbuilt roads count as tracks). No terrain key is printed on sheet C. By sight there are four
line symbols, recorded separately:

| symbol on the sheet | recorded as | note |
|---|---|---|
| two thin solid grey parallel lines | `road` | the coast road |
| two thin DASHED grey parallel lines | `dashedroad` | a second road-like symbol, NOT in the task's list; see decision 1 |
| blue line with cross ticks | `railroad` | one line, Tobruk to the east edge |
| single thick dashed grey line | (track, not traced) | dense net everywhere |

Also printed, and not a route: a blue dotted band running ALONG hexsides from Sollum (C4021/C4121) south to the
bottom edge near C0120/C0121 (the frontier wire).

## Counts (`scratch/check_paths.R`: every consecutive pair adjacent, every hex a land hex of `map_hexes` after the overlap rule; 0 failures)
| type | chains | links |
|---|---|---|
| road | 6 | 31 |
| dashedroad | 5 | 45 |
| railroad | 1 | 38 |

Each type is one connected piece except: solid road is two pieces (C4901...C4021 with the Bardia spur, and
C4131...C4034) joined by a dashedroad stretch; dashedroad is three pieces (Tobruk by-pass/El Adem group,
Sollum-Sidi Barrani, Siwa road).

## The lines
- Coast road (solid): enters at the west edge in C4901 (= B4934), C4902 C4903 C4904 C4804 C4805 C4806 Tobruk
  C4807, C4708 C4608 C4609 C4610 ... C4615, C4516 ... C4519, C4419, C4320. In C4320 a short solid spur goes east
  into Bardia C4321; the main line goes south C4220 C4120 to Fort Capuzzo C4020 and east to Sollum C4021.
- At Sollum C4021 the solid road CHANGES to the double-dashed symbol: C3922 C3822 C3823 C3824 C3825 C3926
  (Buq Buq dot sits on the C3926/C3927 hexside) C3927 C4027 C4028 C4029 C4130 C4131. Inside Sidi Barrani C4131
  it changes back to SOLID: C4132 C4032 C4033 and off the east edge through the east side of C4033, i.e. into
  C4034 = D4001 (not printed on C; written as C4034 in the path file).
- Double-dashed around Tobruk: (a) from the coast road in C4904 south through C4803, C4704 (Acroma), C4705,
  C4605, C4506 to C4507; (b) from Tobruk C4807 south through C4707, C4607 to C4507; (c) C4507 (El Adem dot is on
  the C4507/C4508 hexside) C4508 C4509 C4510 and north-east back to the coast road in C4610.
- Double-dashed Siwa road: Siwa C0127 C0227 C0327 C0426 C0527 C0627 C0728 C0828 C0929 C1029 C1130 C1230 C1331
  C1332 C1432 C1533 C1633 C1733 C1833 C1934, leaving through the upper-right side of C1934 into C2034 = D2001
  (not printed on C; written as C2034).
- Railroad: Tobruk C4807 C4707 C4607 C4608 C4609 C4510 C4511 C4411 C4412 C4313 C4314 C4315 C4316 C4216 C4217
  C4218 C4119 C4019 C4020 (Capuzzo) C3921 C3821 C3722 C3622 C3523 C3423 C3324 C3325 C3326 C3226 C3227 C3328 C3329
  C3429 C3430 C3531 C3631 C3632 C3633, ending at the east side of C3633, i.e. into C3634 = D3601 (not printed
  on C; written as C3634). No branches. It does not reach the west or south edges.

## Sheet-edge exits for the neighbouring agents
| line | leaves C at | continues in |
|---|---|---|
| coast road (solid) | west side of C4901 | B4934 (same hex), then west |
| coast road (solid) | east side of C4033 | D4001 |
| Siwa road (double-dashed) | upper-right side of C1934 | D2001 |
| railroad | east side of C3633 | D3601 |

## Stretches not certain (both readings)
1. C4807-C4708 (coast road leaving Tobruk). The road runs out of Tobruk exactly along the C4807/C4707 hexside
   to the vertex C4807/C4707/C4708 and then into C4708. Reading A (in the file): C4807-C4708. Reading B:
   C4807-C4707-C4708 (the road clips the corner of C4707 by under 20 px; the automated reading had C4707-C4708).
2. Railroad at Tobruk. The cross ticks start in C4707 about 12 px below the C4807 hexside; the line colour
   continues over the brown rim into the Tobruk hex. Reading A (in the file): the line starts in C4807.
   Reading B: it starts in C4707.
3. Double-dashed C4807-C4707-C4607-C4507 runs within 10-20 px west of the hexside column C4707|C4708 and
   C4507|C4508. Reading A (in the file): C4707 and C4507. Reading B: C4708 and C4508.
4. C0426 (Siwa road). The two lines run 25-45 px west of the C0426/C0427 hexside for the whole height of the
   row. Reading A (in the file): C0426. Reading B: C0427. (The automated reading also had C0426.)
5. Railroad C4316-C4216 crosses about 30 px from the vertex shared with C4317. Reading A (in the file):
   direct. Reading B: C4316-C4317-C4216. Same kind of near-vertex crossing at C4609-C4510 and C4218-C4119,
   both read as direct.
6. Exact hex where the symbol changes solid/dashed: at Sollum the solid lines stop just west of the town dot
   and the dashes start at the dot (both in C4021); at Sidi Barrani the change is under the place name inside
   C4131. Both changes are inside the named hex, so no link is affected.
Nothing on the sheet was unreadable; there are no silent bridges in the file.

## Comparison with the automated reading (`C_edge.txt` decoded as in `data-raw/maps.R`)
- Road: 49 automated road links. 42 lie on a line I traced (27 on solid road, 15 on double-dashed), 7 are
  wrong: C0717-C0817, C1417-C1418, C2819-C2919, C3017-C3018 (single-dash tracks and/or the frontier wire),
  C3533-C3632 and C3631-C3632 (the railroad and a track, no road), C4707-C4708 (see uncertain 1). The
  automated reading therefore did not separate solid from double-dashed. It missed 4 of my 31 solid links
  and 30 of my 45 double-dashed links.
- Railroad: 9 automated links, 4 confirmed (C4216-C4217, C4216-C4316, C4510-C4511, C4607-C4608), 5 wrong
  (C3621-C3721 and C3629-C3630 are one or two columns off the printed line; C4008-C4108 and C4008-C4109 have
  no railroad at all; C4218-C4219 should be C4218-C4119). It missed 34 of 38.

## The "ridges" of rows 42-45
The 59 hexsides are not a misread railroad. What is printed there is a brown stippled band centred on the
hexsides and fraying into BOTH adjoining hexes, running along the zigzag row boundaries so that the enclosed
hexes show pale centres ringed in brown. It covers the boundaries of rows 43 to 47 roughly from column 04 to
column 20 (El Adem, Sidi Rezegh, Gambut area). It is distinct from the grey band with stipple on one side
only (west of Tobruk, Sollum-Sofafi) and from the plain brown blotches inside hexes. Rule 8.x states that
slope and escarpment marks lie on the down side while a ridge costs the same both ways; a two-sided band fits
that, but the sheet has no key, so "ridge" stays an open question rather than a confirmed reading. The
railroad and the Trigh Capuzzo track run through the same hexes, which may have added noise. I did not check
the 59 sides one by one (out of scope).

## Decisions for the orchestrator
1. `dashedroad`: what is it in game terms? Candidates the source allows: a road that is unbuilt at the start
   (case 8.x: counts as track until built) or a lesser road class. I did not decide. The path file uses a third
   keyword `dashedroad`; `data-raw/maps.R` needs a mapping for it (or drop those lines). The scenario lists of
   finished roads may settle it.
2. The railroad Tobruk-east edge may likewise be unbuilt in 1940 under case 8.x; `state = "open"` for all
   routes would then be wrong. Not decided here.
3. The path file contains three hexes that are not printed on sheet C (C2034, C3634, C4034) so the chains
   reach D2001, D3601, D4001. All are land hexes in `map_hexes`. Drop them if chains must stay on the sheet.
4. `map_hexes` documentation says region is unknown for C; the sheet prints "LIBYA" west and "EGYPT" east of
   the frontier wire. Not my file; noted only.
5. Place dots on hexsides: El Adem (C4507|C4508) and Buq Buq (C3926|C3927); `locations` did not list them in
   my query, so nothing to reconcile, but worth knowing when they are added.
