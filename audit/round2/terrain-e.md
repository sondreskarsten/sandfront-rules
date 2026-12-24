# Round 2, agent `terrain-e`: map sheet E (n191) re-read against the printed key

Branch `round2/terrain-e`, base 47c1955. Only new text files were added; no code, data or existing map
file was changed, so `data-raw/maps.R` still builds the same data until the orchestrator wires these in.

## Files

| File | Content | Lines |
|---|---|---|
| `data-raw/maps/E_rivers.txt` | complete river reading of sheet E, `<major|minor|lake> <hexA> <hexB>` | 354 |
| `data-raw/maps/E_terrain_fix.txt` | hexes whose terrain differs from `E_hex.txt` | 32 |
| `data-raw/maps/E_sides_fix.txt` | `drop` lines for the 40 automated wadi sides | 40 |
| `data-raw/maps/E_places.txt` | teal dots and black dots with printed names | 20 |
| `scratch/check_rivers.R` (not committed) | adjacency, duplicates, sea or unprinted hexes, loose ends, comparison with the automated sides | |

## Method

- Own Chrome tab on n191, closed at the end. Nothing downloaded, no localStorage written.
- Grid calibrated on printed numbers: 0101 centre x 152, y 10149, spacing 188.2 by 161.8, even rows +94.
  A red hex-id overlay agreed with the printed numbers in every view.
- Rivers: a page script measured, on every hexside of the sheet, the width of the blue band across the
  side and whether it holds dark outline pixels. That gave a draft. I then looked at the whole delta
  (rows 17-44, columns 14-34) at scale 0.6 with the draft drawn over the print, and at the Nile and both
  outlined branches end to end at scale 1.0 (27 views), and corrected the draft by eye. All sides where
  the script was unsure (band wider than its window, or thinner than its threshold) were decided by eye.
- `check_rivers.R` then listed every river end that has no continuation at its hexside corner. That found
  one wrong pair and five missing sides, each re-checked in a zoom and fixed. The 13 ends left are all
  printed ends (list below).
- Terrain: every `a`/`A` hex and every coast and lagoon hex of rows 30-44 at scale 0.8 to 1.0 with the
  current code letter drawn beside the hex number; doubtful ones at scale 1.6 to 2.2.
- Places: whole sheet at scale 0.42 (11 views) plus the delta views; a page scan for solid dark dots
  found the same 13 black dots and nothing else. The same scan for teal dots was not reliable (it missed
  four known dots), so the teal list rests on the eye only.

## 1. Swamp and salt marsh

**Swamp (cream ground, fine green dashed hatching with tufts): 27 hexes**

E3311, E3312, E3412, E3413, E3414, E3921, E3922, E3923, E3924, E3925, E3926, E4019, E4020, E4021, E4022,
E4024, E4025, E4119, E4120, E4122, E4123, E4124, E4131, E4132, E4224, E4225, E4230.

14 of them were coded salt marsh (`a`/`A`), 13 were coded clear (`c`/`C`): E3412, E3413, E3922, E3923,
E3924, E3926, E4019, E4020, E4119, E4120, E4131, E4132, E4224, E4230.

**True salt marsh (cracked pale green with yellow lines): 9 hexes, all already coded `a`/`A`**

E2218, E2219, E2316, E2317, E2318, E2415, E2416, E2417 (Wadi Natrun, inside a closed brown ring) and
E3102 (a small cracked patch on the land corner of a mostly sea hex).

Round 1's "E2316-E2319, E2416-E2418" was approximate: E2319 and E2418 are plain cream, E2415 is marsh.

**Coded salt marsh but neither marsh nor swamp is printed: 4 hexes**

| Hex | Printed | Line in the fix file |
|---|---|---|
| E2424 | cream about 60%, olive about 40%, no pattern | `delta ?` (other reading: clear) |
| E3512 | cream, training-area figures, Dekheila dot, brown slope ink at the bottom | `clear` |
| E3613 | Alexandria city blocks on cream, harbour water | `clear` (major city comes from `locations`) |
| E3817 | cream coast strip with the Idku dot, sea north, lake south | `clear` |

**Uncertain swamp lines**

- E3921 `swamp ?`: hatching on about 55% of the hex, olive and cream on the rest. Other reading: delta.
- E4225 `swamp ?`: a spit a few pixels wide; hatching is visible only on its western half. Other
  reading: clear.
- E3312: hatching on the left 60%, cream on the right. Written as swamp without a mark.
- E4132: the land is hatched except a mustard corner at the bottom.

## 2. Rivers

Two symbols are printed, as round 1 said, and the dark outline is what separates them:

- **Major**: wide band (35 to 60 px) with a darker blue outline or line along it. It wanders and often
  lies inside a hex beside the hexside.
- **Minor**: plain light blue band, 15 to 30 px, no outline, drawn exactly on the hexsides.

Width alone does not separate them (some canals are 34 px). The minor band is wider than the key's 13 px
sample and does not wander, so it does not look exactly like the key drawing. It is the only other river
symbol on the sheet.

**Counts in `E_rivers.txt`: 102 major, 237 minor, 15 lake.**

Against the automated reading (311 major, 2 minor):

| | Sides |
|---|---|
| automated major, confirmed major | 72 |
| automated major, printed as minor | 232 |
| automated minor, confirmed minor | 2 (E3614/E3615, E3828/E3929) |
| automated river side with no river printed | 7 |
| new river sides the automated reading did not have | 33 (30 major, 3 minor) |

The 7 not printed as rivers: E0819/E0820 (tip of the lake), E3514/E3613 and E3613/E3714 (harbour water
and city coast), E3614/E3714, E3616/E3717 (lake shore), E4026/E4127 and E4128/E4228 (lagoon shore).
Eight of the 33 new sides were automated *wadi* sides (for example E3023/E3124).

**What is major**

- The Nile from the south edge (E0127/E0128) to Cairo and on to the fork at the corner of E2027, E2028,
  E2128.
- The western (Rosetta) branch from that fork to the sea at E4018/E4019. Outlined all the way.
- The eastern branch only from the fork to the corner of E2327, E2328, E2427. North of that corner the
  band continues with no outline, so it is in the file as minor. **A reader expecting the Damietta
  branch to be a major river to the sea will not find it in the print.**
- A dead-end outlined arm: E2425/E2426, E2326/E2426, E2326/E2327. It touches no other river.

**Assigning the major band to hexsides.** South of Cairo and at several bends the band lies inside a hex
(for example inside E1530, E1730, E0529, E2924, E3124). I gave it to the chain of hexsides nearest to
the band so the chain is unbroken. Places where the other chain is nearly as close:

- E1828/E1929: the band lies inside the bottom of E1929, 20 to 50 px above this side.
- E1530/E1531: the band lies inside the right part of E1530.
- E2923/E2924 and E3123/E3124: the band lies 10 to 60 px right of the side, inside E2924 and E3124.
- E2125/E2225 and E2126/E2225: the band lies inside the bottom of E2225.

**Other river doubts**

- E3022/E3023 and E2923/E3023 (loop round E3023): plain band, in the file as minor. It is wider than
  other canals where it joins the Nile and a short dark line lies in it there. Other reading: major.
- E2328/E2427: plain band with one short dark stroke. In the file as minor.
- E4018/E4019 (river mouth): E4018 is coded sea. It holds a thin strip of west bank. The side will fall
  out of `map_sides` unless E4018 becomes a land hex.
- E3634/E3734: a canal runs on it, but E3634 is an unnumbered edge hex that is not in `E_hex.txt`. Not in
  the file.
- The 13 loose ends are printed ends: south map edge (E0127/E0128), east edge (E2334/E2433,
  E3633/E3734), the dead arm (2), the sea (E4018/E4019, E4032/E4033), lagoon shores (E3921/E3922,
  E3925/E4025, E4026/E4027, E4128/E4129), Alexandria (E3614/E3715), and a canal tail that stops inside
  E3928 (E3927/E4027).

**Lake sides (15).** A side is `lake` when water of an inland lake or lagoon covers at least 70% of its
length and both hexes hold land.

- Lake south-west of the Nile (E0819-E0824, E0922-E0924): E0820/E0821, E0821/E0822, E0822/E0922,
  E0822/E0923, E0823/E0923, E0823/E0924, E0923/E0924, E0721/E0820 (73%).
  Partly covered and left out: E0821/E0922 (64%), E0819/E0820 (45%), E0922/E0923, E0924/E0925.
- Water south of the Alexandria coast strip: E3513/E3514, E3413/E3513. **Both readings:** it is enclosed
  by land on the sheet, but the Alexandria port anchor is printed in the same water, so it may be meant
  as harbour (sea). Left out as partly covered: E3513/E3613 (64%), E3514/E3613 (52%).
- Lake at Idku: E3717/E3718.
- Lagoon east of Rosetta: E3922/E4021, E3922/E4022, E4024/E4124, E4128/E4227. The lagoon has a narrow
  mouth to the sea in E4226, so "lake" or "sea" is open. Its all-water hexes E4023, E4125, E4126 are
  coded sea and I left them so; sides touching them are not in the file. If the lagoon is to count as a
  lake these would be added: E4022/E4023, E4023/E4123, E4023/E4124, E4024/E4125, E4025/E4125,
  E4025/E4126, E4026/E4126, E4124/E4125, E4125/E4224, E4126/E4127, E4126/E4225, E4127/E4226,
  E4225/E4226, E4226/E4227.

## 3. Wadis

**No wadi is printed on sheet E.** A colour scan of every hexside for the wadi green found nothing, and
none of the 40 automated wadi sides shows a green band in the views. They are teal railroad lines on
olive ground, olive-to-cream edges, or river bands (8 of them are now river sides). All 40 are `drop`
lines in `E_sides_fix.txt`. No `set` lines.

## 4. Mountain

E1020, E1121, E1122: each holds an irregular darker blob (169,138,41) inside the lighter rough tone
(188,163,87). The blob does not follow a hexside and has no speckle. **Mountain by the shape test.** The
blob covers roughly 35 to 45% of each hex; the rest is rough. Not changed. I did not search the sheet
for other dark blobs.

## 5. Olive and mustard

**Olive hexes outside the delta proper** (rows 01-19; terrain not changed, all are coded `l`/`L` and the
print agrees):

- Row 01: E0126, E0127. Row 02: E0226, E0227. Row 03: E0322, E0323, E0324, E0327, E0328.
- Row 04: E0423, E0424, E0426, E0427, E0428. Row 05: E0524, E0525, E0526, E0528, E0529.
- Row 06: E0623, E0624, E0625, E0626, E0628.
- Row 07: E0720-E0727, E0729. Row 08: E0819, E0823-E0827, E0829.
- Row 09: E0926, E0930. Rows 10-13: E1030, E1130, E1229, E1230, E1330.
- Rows 15-19: E1530, E1629, E1729, E1828, E1928, E1929.

The block E0322-E0827 west of the river (round the lake) joins the valley strip at E0327/E0328 and
E0427/E0428. Rows 20 and 21 (E2027-E2030, E2127-E2131) are at the fork; I counted them as delta.

**Mustard blobs at E3818 and E3919**: flat mustard (217,173,27) with an irregular edge and a cream rim.
The colour is the same as the desert fill in the west of the sheet (217,171,21 at E1701). The same blobs
are at E4030-E4033 and E4130, E0527, E0627. By the key this is the desert symbol. All are already coded
desert; nothing changed.

## 6. Places

**Teal dots: 7. No palm symbol (oasis) is printed on sheet E.**

| Hex | Kind | Name as printed |
|---|---|---|
| E2024 | village | Jebel Hamzi |
| E2418 | village | Wadi Natrun |
| E2520 | bir | Bir Victoria |
| E3002 | village | El Alamein |
| E3007 | village | El Hamman |
| E3109 | village | Burg el Arab |
| E3516 | village | Kafr el Douwar |

**Black dots with black names: 13**

E1728 Mena, E2031 Heliopolis, E2132 Abassia, E2133 Almaza, E2632 Bilbeis, E2829 Zagazig, E3027 Tanta,
E3212 Amiriya, E3512 Dekheila, E3815 Aboukir, E3817 Idku, E4019 Rosetta, E4227 Baltim.

- Zagazig sits on the E2829/E2930 hexside, centre just inside E2829. Other reading: E2930.
- Aboukir and Rosetta are ports in `locations`; their dots are black too.

## 7. Sea, land and major city

- **Major city block pattern as printed:** Alexandria E3613, E3714. Cairo E1730, E1829, E1830, E1930,
  E1931. Helwan E1430. This equals `locations`. Round 1's key report named E1831 for Cairo; E1831 has no
  blocks, E1829 has.
- **E0821 is coded sea.** It is the inland lake, about 85-90% water, with a small land corner at the
  north-west and at the south. Fix line `E0821 lake ?`. Other reading: leave it out of the map.
- No all-sea or all-lake hex is coded as land.
- Sea-coded hexes with a sliver of land (under about 8% of the hex), left as sea: E3103, E3201, E3309,
  E3511, E3612, E3816, E4018, E4121, E4226, E4231. E3816 and E3612 carry a few pixels of the coast road.
- Even-row hexes in column 34 (E2434, E2634, ... E4034) are drawn as unnumbered part hexes at the east
  edge and are not in `E_hex.txt`.
- A pale green oval is printed in the sea on the E3816/E3717 border and another off E4121. No key symbol
  matches. Not recorded as terrain.

## What the orchestrator must wire

1. `data-raw/maps.R`: remove all `V` and `N` sides of sheet E from the edge reading and take river sides
   from `E_rivers.txt` (`major` to "major river", `minor` to "minor river", `lake` to a lake hexside
   feature, which `side_codes` does not have yet).
2. Apply `E_sides_fix.txt` (40 wadi drops).
3. Apply `E_terrain_fix.txt`; `hex_codes` has no swamp or lake code. Lines ending in ` ?` need a look.
4. `E_places.txt`: `village`/`bir` to `place`; `blackdot` is a new kind.
5. Tests that count river or wadi sides on E, or expect salt marsh on the coast, will change.

## Decisions needed

1. Is the plain band a minor river everywhere, including the eastern branch north of E2328?
2. Lagoon and the water behind Alexandria: lake or sea?
3. E0821: lake hex or not on the map? E4018: land hex so the river mouth side survives?
4. Is a black dot a village?
5. Mixed hexes E2424, E3921, E4225 (the governing-terrain question from round 1).
