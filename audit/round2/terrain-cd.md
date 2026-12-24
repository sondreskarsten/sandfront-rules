# Round 2, agent `terrain-cd`: sheets C (n189) and D (n190) against the printed key

Branch `round2/terrain-cd`, base 47c1955. Only new text files were added; no code, data or existing map
file was changed. Nothing is wired: `data-raw/maps.R` does not read the new files yet (section 9).

## 1. What was done

- Read both sheets by eye in my own Chrome tab (closed; nothing downloaded; no localStorage written), and
  the key on sheet A (n187) for the Railroad, Unfinished Railroad, Border, Mountain and Rough swatches.
- Sweep of each whole sheet at scale 0.45 (18 views per sheet, plus the bottom rows of D), then views at
  0.8 to 3.0 of every hex or line named below. Hex positions were calibrated on printed numbers on both
  sheets (0101 centre x 110, y 10133; 188.2 px per column; 161.8 px per row; even rows +94 px).
- Canvas pixel checks, used only as a second instrument beside the eye:
  - compact teal components (village dots, palms), compared with the dots found by eye;
  - share of "mountain core" colour (R 140-177, G 112-151, B under 70) in the central disc (radius
    58 px) of every hex, which finds the two-tone mountain symbol and ignores hexside bands;
  - share of desert colour in the `v` hexes;
  - teal along every hexside, compared with the border chain traced by eye.

## 2. Counts

| File | Lines | Content |
|---|---|---|
| `data-raw/maps/C_terrain_fix.txt` | 15 | 6 certain, 9 marked `?` |
| `data-raw/maps/D_terrain_fix.txt` | 17 | 15 certain, 2 marked `?` |
| `data-raw/maps/C_places.txt` | 39 | 25 villages, 7 birs, 7 oases |
| `data-raw/maps/D_places.txt` | 18 | 14 villages, 4 birs, no oasis |
| `data-raw/maps/C_sides_fix.txt` | 6 | 6 `drop` (all 6 "major river" sides) |
| `data-raw/maps/D_sides_fix.txt` | 10 | 10 `set slope` |

## 3. Item 1: mountain

The key's mountain is a dark blob with a lighter rim inside the hex. Slope and ridge ink is the same
dark colour but lies as a band on hexsides.

Sheet C, 15 hexes coded `m`/`M`:

| Hex | Printed | Verdict |
|---|---|---|
| C0808 | dark core inside a lighter khaki area; core share of the central disc 0.83 | mountain, kept |
| C1004 | the same; core share 0.86 | mountain, kept |
| C4314, C4411, C4414, C4416, C4507, C4514 | cream centre ringed by brown bands that speckle into both neighbouring hexes; no blob | clear (ridge hexsides); 6 fixes |
| C4709-C4715 | 55 to 65% sea; the land strip is wholly covered by the dark band ink along the 47xx/46xx hexsides; no cream, no khaki, no two-tone blob | land terrain cannot be seen; written `clear ?` |

- C0904 is coded rough but carries the same dark core as C1004 (core share 0.63; the core runs from
  C1004 into C0904). Written `mountain ?`. Readings: mountain / rough (both tones are in the hex).
- Not mountain by the pixel check and by eye: C4413, C4515, C4611 (flat khaki blob, rough, as coded).

Sheet D, 10 hexes coded `m`/`M`:

| Hex | Printed | Verdict |
|---|---|---|
| D2120 | two-tone blob, about a third of the hex, rest cream; core share 0.70 | mountain, kept |
| D3905-D3909, D3809-D3812 | one flat khaki tone with cream gaps; dark band with speckle along the south hexsides, inside these hexes; D3909 and D3812 are 35 to 40% land | rough; 9 fixes |

- The same two-tone blob as D2120 is printed in three hexes not coded mountain: D1713 (coded rough,
  core share 0.47), D2223 (coded clear, 0.48), D2332 (coded clear, 0.42). No other D hex reaches 0.14.
  Written `D1713 mountain`, `D2223 mountain ?`, `D2332 mountain ?`. The `?` is only the open
  mixed-hex rule: the blob covers 30 to 45% of each hex, as in D2120.
- D1815 is a flat khaki blob: rough, as coded.

## 4. Item 2: `v` cells

Sheet D has none. Sheet C has 8. All are the edge of the flat mustard desert fill against plain cream.
None shows heavy vegetation, salt marsh or anything else. No line was written for them, because the
current reading is already desert; the four near one half are in the uncertain table.

| Hex | Desert share of the hex | Reading |
|---|---|---|
| C0124 | 0.76 | desert |
| C0420 | 0.74 | desert |
| C0222 | 0.72 | desert (the name "El Al Thed" overprints it) |
| C0322 | 0.60 | desert |
| C0125 | 0.48 | desert / clear |
| C0223 | 0.48 | desert / clear |
| C0421 | 0.44 | desert / clear |
| C0126 | 0.43 | desert / clear |

For comparison C0611, coded `d`, measures 0.42, so the previous reader called hexes under one half
desert.

## 5. Item 3: sea and land

- **D3616**: land. The coast cuts the hex; about 30% is land, khaki (rough) fill. The road and the
  railroad both cross that corner between D3615 and D3517. Written `D3616 rough`.
- **C4906**: coded sea, but about 25% is land (lower left), covered by escarpment and khaki ink. Its
  neighbour C4907 has about the same land share and is coded land. Written `C4906 clear ?`. Readings:
  land with terrain not visible / sea.
- Every other coast hex on a traced road or railroad is coded land and is land in print: C4901-C4904,
  C4804-C4807, C4708, C4021, C3922-C3926, C4027, C4028, C4130-C4133, D4001, D4002, D3422, D3517-D3521,
  D3330, D3331, D3232, D3134.
- No all-sea hex is coded land. Hexes with a small land corner are coded both ways (uncertain table).
- D3716 `A` is right: a yellow cracked strip along the shore. D3233, D3331, D3332 `A` likewise.
- C4019 is coded with water (`C`) but is inland; only the water flag is wrong, not the terrain.
- D3234 is drawn as half a hex at the sheet edge, no number: left as not printed.

## 6. Item 4: hexsides

**(a) The 6 "major river" sides on C** (C3719/C3818, C3819/C3920, C3819/C3919, C3820/C3920, C3921/C4020,
C4021/C4121). Nothing blue is printed there. All six lie on the teal dotted line of (b). No river is
printed anywhere on sheet C. All six are in `C_sides_fix.txt` as `drop`. Not checked: whether a slope
or escarpment band also lies on C4021/C4121 (grey ink ends at that vertex).

**(b) The teal dotted line.** It is a row of thick teal dots centred on hexsides, from the coast north
of Sollum to the bottom edge of the sheet. "LIBYA" is printed west of it and "EGYPT" east of it. The
key's "Border" swatch (looked at again at 2.6x) shows only plain grid lines, no dots. So the line
matches no key swatch as printed; "Border" is the only key entry it can be. Undetermined in the strict
sense. No rule read in round 1 gives a border an effect. 83 hexsides, north to south (all C):

4121/4122, 4021/4121, 4020/4021, 3921/4020, 3920/3921, 3820/3920, 3819/3920, 3819/3919, 3818/3819,
3719/3818, 3718/3719, 3618/3718, 3617/3618, 3518/3618, 3518/3519, 3418/3519, 3418/3419, 3319/3418,
3318/3319, 3218/3319, 3218/3219, 3119/3219, 3119/3120, 3019/3120, 3019/3020, 2920/3019, 2919/2920,
2819/2920, 2819/2820, 2720/2820, 2720/2721, 2620/2720, 2619/2620, 2520/2620, 2520/2521, 2420/2520,
2419/2420, 2320/2419, 2319/2320, 2219/2319, 2218/2219, 2119/2218, 2118/2119, 2018/2118, 2017/2018,
1918/2017, 1917/1918, 1817/1917, 1816/1817, 1717/1816, 1716/1717, 1616/1717, 1616/1617, 1517/1617,
1517/1518, 1417/1518, 1417/1418, 1318/1418, 1318/1319, 1218/1318, 1217/1218, 1118/1218, 1118/1119,
1018/1119, 1018/1019, 0919/1019, 0919/0920, 0819/0919, 0818/0819, 0719/0818, 0718/0719, 0618/0719,
0618/0619, 0519/0619, 0519/0520, 0419/0520, 0419/0420, 0320/0420, 0320/0321, 0220/0321, 0220/0221,
0121/0220, 0120/0121.

Every pair is adjacent and the chain is connected (`scratch/check.R`). Each segment was read in a
screenshot; the pixel scan agrees on 65 and is blind on the rest (wadi, slope ink or desert under the
dots). The line shares 11 sides with wadis and 7 with slopes that the data already has; those are
printed too and stay. West of the line is Libya, east is Egypt, which gives `region` for sheet C.

**(c) Errata escarpment D2228/D2328.** Not printed. The grey escarpment band runs along the two upper
sides of D2227 (ending at the D2227/D2328/D2228 vertex) and starts again on D2328/D2329. The side
D2228/D2328 between them carries no grey ink; it is a gap of one hexside in an otherwise continuous
line. The data matches the print (it has D2328/D2227, D2328/D2329, D2428/D2329, D2429/D2329 and not
D2228/D2328). The errata gives no direction. On both neighbouring sides the band lies in the southern
hex, which would make D2228 the lower hex; that is an inference, not a reading. Not in
`D_sides_fix.txt`.

**Other sides.**
- D38xx/D39xx: the slope band under the rough hexes is continuous, and the data has only 8 of its
  sides. 10 more are in `D_sides_fix.txt` (upper = the southern hex; the band lies inside the northern
  one). Read at 0.8, not at higher zoom.
- C46xx/C47xx: the data has 11 slope sides with the 47xx hex as the lower one. At 1.5x the ink lies on
  both sides of these hexsides: solid from the hexside to the coast inside 47xx, and a band that
  breaks into speckle inside 46xx. By the key that is the ridge symbol. Round 1's key agent read slope,
  down side north. Both readings recorded; no line written.

## 7. Item 5: railroad symbol

Key (viewed at 2.2x): Railroad is one unbroken line with cross ticks. Unfinished Railroad is separate
crosses with gaps between them.

- **Sheet C, Tobruk to C3633: Unfinished Railroad** along its whole length. Separate crosses were seen
  at C4707, C4608-C4610, C4511-C4412, C4315-C4316, C4217-C4119, C4019, C3921-C3722, C3523, C3326,
  C3429-C3430, C3632-C3633. No stretch shows an unbroken line. At C4313-C4316 a track is printed along
  it, which can look like a solid line at low zoom.
- **Sheet D, D3601 to D3613, and the loop D3613-D3514-D3515-D3615: Unfinished Railroad** (separate
  crosses), as recorded.
- **Sheet D, D3714 (Mersa Matruh dot) - D3715 - D3615 - D3616 - D3517 and east: Railroad** (unbroken
  line with ticks), as recorded.
- The symbol changes at **D3615**, where the unfinished loop meets the finished line from Mersa Matruh.
  It does not change at the C/D sheet edge.
- So `C_paths.txt` should say `unfinished_railroad` for its one railroad chain. `D_paths.txt` agrees
  with the print. One detail: the finished line passes through the D3616 land corner between D3615 and
  D3517, while the path file goes D3615-D3516-D3517; I did not settle that crossing.

## 8. Items 6 and 7: places and other symbols

All dots and palms are in the two place files. Notes:

- Dots on a hexside: **El Adem** (C4507|C4508, written C4507) and **Buq Buq** (C3926|C3927, written
  C3926). The dot centre is about 10 to 15 px on the written side.
- **"Giarabub Oasis"** is printed once, between two palms, C0718 and C0919, about equally far from
  both. Both lines carry the name and a ` ?`. One of them is an unnamed palm. C0716 has its own name
  "El Qaqa". C0130 is a palm with no name. Giarabub itself is a dot (village) in C1014.
- The palm at the left edge of sheet D beside D0201 is the C0233 palm (El Al Eqs). Sheet D has no palm
  of its own.
- Names with no dot and no symbol, so not in the files: Halfaya Pass, Trigh Capuzzo, Trigh Zueia,
  Piccadilly Circus, Oxford Circus (sheet C); The Qatara Depression (sheet D).
- Tobruk and Bardia are major-city blocks, no dot.
- **Qasara** (D3517): the dot is overprinted by the road; teal, same size as the Gerawla dot.
- Spellings as printed and differing from `locations`: "Bir el Sheferzen" (Bir Scheferzen), "Fort
  Maddelenna" (Fort Maddalena).
- Names I am not sure I read letter for letter: **Emr Elvallis** (C4122; possibly "Emr El vallis"),
  **El Meseeca** (C0805; the fifth and sixth letters could be "ce"), **El Cuasc** (C3111). No name was
  unreadable.
- Not in `locations`: all but Sollum, Sidi Barrani, Sidi Omar, Bir el Sheferzen, Fort Maddelenna,
  El Grein, Giarabub, Siwa, Mersa Matruh.

Other key symbols in land hexes:

| Symbol | Where |
|---|---|
| Port anchor | C4807 (Tobruk, in the sea corner of the city hex), C4321 (Bardia), C4022 (sea hex beside Sollum C4021), D3814 (beside Mersa Matruh D3714) |
| Training area ("AXIS" figures) | C4807, C4321 |
| Airfield, flying boat signs | none on C or D |
| Lake, river | none on C or D |
| Gravel missed by the colour reading | D0630, D0531, D0430, D0432 (pebble pattern fills each hex; in the fix file) |

## 9. Uncertain hexes (both readings)

| Hex | Reading A (in the file, or kept) | Reading B | Why |
|---|---|---|---|
| C4709-C4715 | clear `?` | mountain as coded, or rough | land strip is all band ink; no terrain visible |
| C0904 | mountain `?` | rough | dark core 0.63 of the central disc, lighter tone around it |
| D2223, D2332 | mountain `?` | clear | two-tone blob on 30 to 40% of the hex |
| C4906 | clear `?` (land) | sea | about 25% land, terrain hidden by ink |
| C0125, C0223, C0421, C0126 | desert (kept) | clear | desert share 0.43 to 0.48 |
| C4129 | land (kept) | sea | about 12% land |
| C4122 | land (kept) | sea | about 20% land; carries the Emr Elvallis dot |
| D3911 | rough land (kept) | sea | about 8% land |
| D3813, D3814 | land (kept) | sea | 5 to 8% land; D3814 carries the port anchor |
| D3621 | land (kept) | sea | about 5% land (tip of a point) |
| D3425, D3428 | land (kept) | sea | 7% and 12% land |
| C4719, D3910, D3815, D3429, D4003, D4101 | sea (kept) | land | 2 to 12% land |
| C4507 / C4508 | El Adem in C4507 | C4508 | dot on the hexside |
| C3926 / C3927 | Buq Buq in C3926 | C3927 | dot on the hexside |
| C0718 / C0919 | both named Giarabub Oasis `?` | one of them unnamed | one name, two palms |

Land shares are estimates by eye from screenshots.

## 10. What the orchestrator must wire

1. `data-raw/maps.R` reads none of the six new files. It needs: terrain overrides by hex
   (`X_terrain_fix.txt`, an optional trailing ` ?`); places (`X_places.txt`: hex, kind, name; name `-` =
   none; a trailing ` ?` on two C lines; one D name is in double quotes as printed); side corrections
   (`X_sides_fix.txt`: `drop A B`, `set <feature words> <upper> <lower>`).
2. Two fixes are hexes that are now sea and absent from `map_hexes`: **D3616** and **C4906**. They must
   be added as land (coastal), not just re-typed. The traced road and railroad already pass D3616.
3. `hex_codes` has no problem with these files (no swamp or heavy vegetation on C or D).
4. Overlap: `distinct(hex)` keeps the western sheet's reading for a shared column. None of my fixes is
   in column 01 or 34.
5. `C_paths.txt`: change the one `railroad` chain to `unfinished_railroad` (section 7). Not my file.
6. `region` for sheet C can be set from the border chain in section 6(b).
7. Places should set `place` and `name` in `map_hexes`; a dot whose name begins "Bir" is `bir`.

## 11. Decisions needed

1. Which terrain governs a mixed hex (open since round 1). It decides every `?` mountain line and the
   four half-desert hexes.
2. C4709-C4715: accept `clear`, or keep them as something else. The print shows no terrain.
3. Coast hexes with a small land corner: one threshold for land, or leave as coded (section 9).
4. Errata D2228/D2328: add the escarpment the print lacks, and which hex is the lower one.
5. C46xx/C47xx: ridge (my reading) or slope (data and round 1).
6. Giarabub Oasis: C0718 or C0919.
7. Is the dotted line the key's Border, and does it need to be in the data at all.

## 12. Limits

- Terrain classes other than mountain, `v`, gravel and coast were only checked in passing during the
  sweep (rough, salt marsh, desert and gravel agreed wherever I compared a row with the file). I did not
  compare all 2,900 hexes one by one.
- The 59 ridge sides and the other slope, escarpment and wadi sides on C and D were not checked side by
  side, apart from those named above.
- `scratch/check.R` (not committed) checks adjacency of every side and that every place hex is a land
  hex of `map_hexes`. The regression suite was not run: no code or data changed.

## Orchestrator note

`C_border.txt` holds the 83 printed sides plus C4221/C4122, which is not printed: the line stops at the coast vertex of C4121, C4122 and C4221, and the extra side closes it so that `region` can be filled.
