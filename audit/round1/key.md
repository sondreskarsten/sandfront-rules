# Round 1, agent `key`: what the printed map symbols mean

Analysis only. No code or data was changed. Branch `round1/key`, base 2b29fa5.

## 1. Headline

- **A printed TERRAIN KEY exists.** It is on map sheet A (scan image n187), in the sea area, pixel box
  about x 2250-4450, y 250-1950 of the full-size image. It is printed sideways: rotate the image 90
  degrees clockwise to read it. Beside it on the same sheet are a printed copy of chart 8.37 and the
  "Summary of important locations" (the source of `locations`).
- The rules cite this key twice: 8.35 (slope and escarpment direction) and 24.51 (unfinished roads).
- The previous reader's **colour guesses for hex fills were all right** (clear, gravel, desert, rough,
  mountain, salt marsh, delta, sea). The colours sampled from the key match the guessed RGB values
  closely.
- Three things are wrong or missing:
  1. **Swamp exists on sheet E** (green hatching) and was read as salt marsh.
  2. **Heavy vegetation exists on sheet A** (A5131, A5231, A5232, A5333). It was coded `v` or `m` in
     the text files and `v` is mapped to "desert" in `data-raw/maps.R`.
  3. **"Mountain" is over-read.** The dark core of the mountain symbol is printed in the same ink as
     the slope and ridge "splash". Hexes whose land is mostly covered by a slope band were read as
     mountain. D3905-D3908 and D3809-D3811 are rough fill plus slope hexsides. C4711-C4715 are a
     coastal strip covered by slope ink.
- Escarpment is **grey only** in the key and on the map. There is no brown in it.
- The rules give **no rule for which terrain governs movement** in a hex with several terrain types.
  The "largest non-clear terrain covering a quarter of the land" rule has no source that I could find.

## 2. What I did

- Read `/home/claude/swarm/BRIEF.md`, `HARNESS.md`, `data-raw/maps.R`, the `map_hexes` documentation,
  `terrain`, `charts[["8.37"]]`, `locations`, `rules`, `sentences`, and the rules JSON
  (`cna_rules_*.json`, `tables_01.json`, `errata_1979.json`, `rulebook_addenda.json`).
- Read on the scan, in my own browser tab (closed at the end, nothing downloaded, no localStorage
  written): rulebook page 7 (n6, case 4.1), pages 14-15 (n13, n14, cases 8.31-8.48), page 21 (n20,
  14.32-14.34), page 23 (n22, 15.31-15.35), chart 8.37 (n69), and all five map sheets (n187-n191).
- Sampled colours with canvas `getImageData` (dominant colours in a window, 16-level bins, mean RGB per
  bin). Visited about 30 places on the sheets by screenshot.
- Ran a block colour scan of all five sheets for heavy vegetation (section 5.3).

**Not done.** I did not open the chart booklet pages (n96-n109, n171-n178) or n185-n186 to look for a
second key. The key on map A is the one the rules cite, so I stopped there. A colour or symbol sample
on those pages cannot be excluded. Chart 8.37 as printed in the rulebook (n69) is black and white with
no symbol samples. I did not verify the errata escarpment at D2228/D2328.

## 3. Rules text (task 1)

Own words, case numbers as printed. "JSON" means the extracted rules; "scan" means I read the page.

### 3.1 Terrain and features the rules name

Chart 8.37 (n69, and printed again on map A) has these rows, in this order:

| Kind | Names |
|---|---|
| Hex terrain | clear, gravel, salt marsh, heavy vegetation, rough, mountain, delta, desert, major city, swamp |
| In-hex features | village / bir / oasis (one row), railroad, road, track |
| Hexside | ridge, up slope, down slope, up escarpment, down escarpment, wadi, major river, minor river |
| Not printed on the map | fortification levels 1-3, friendly and enemy minefield |

Other names used in the cases: "sand/gravel" for gravel (15.32 scan, 24.35, 24.73); "all-sea" and
"lake" hexsides (10.21); "coastal hex" (24.73, 30.14, 36.3); "town" (59.44, 63.45, marker list 4.24).
The key calls gravel "Rock/Gravel".

### 3.2 A hex with more than one terrain type

- **Movement, breakdown, stacking: the rules are silent.** 8.0, 8.31-8.36, 9.14 and 21.21 speak of
  "the terrain" of a hex in the singular. No case says which terrain governs when a hex shows two.
- **Anti-armor fire (14.33, scan):** terrain effects within a hex, fortifications included, are not
  cumulative. The defending player chooses the best one. Hexside effects are added on top.
- **Close assault (15.35, scan):** terrain effects are cumulative. The exception is hexsides: the
  defender gains from one hexside type only, unless a unit assaults through a hexside that itself
  carries two types. The case gives wadis running along slope hexsides near B5810-B5809 as the example.
- 14.33 implies a hex can hold more than one terrain. 15.35's example (fortification, rough and ridge
  adding up) combines a fortification, one hex terrain and one hexside, so it does not show two fill
  terrains in one hex.
- Roads and tracks (8.33, scan): a unit moving road hex to connected road hex through a road hexside
  ignores other terrain in the hex and hexside, except vehicles at escarpments (8.42).
- Village, bir, oasis and railroad rows of 8.37 say "same as terrain in hex for all purposes".

**Undetermined.** Candidate readings for movement in a mixed hex: (a) the terrain covering most of the
hex; (b) the costliest terrain present; (c) the cheapest; (d) by analogy with 14.33, the best for the
defender in combat and something else for movement. The previous "largest non-clear terrain over 25% of
the land" is a fifth reading with no source. This needs an owner decision.

### 3.3 Hexside feature or in-hex feature

- 8.0 and the heading of chart 8.37 separate a cost "to enter" (hex) from a cost "to cross" (hexside).
  The chart marks hexside costs with a plus sign: they are added to the hex cost (chart legend).
- 8.41 (scan): every wadi in the game has been placed along hexsides.
- 8.35 (scan): slopes and escarpments have an up side and a down side, "see the Terrain Key"; the
  splash contours of the symbol are always on the down side. Ridges have no direction; the case calls
  them two-sided slopes.
- The key (section 4) draws ridge, escarpment, slope, wadi, border, major river and minor river on a
  hexside diagram, and all other terrain as a fill or symbol inside a hex.
- Roads and tracks are in the hex but work through hexsides (8.33).

### 3.4 Major and minor rivers, roads and tracks

- **Rivers.** No case defines which rivers are major. Differences are only in effects: major river +8
  CP non-motorized, prohibited to motorized, L6 in close assault, crossable by road or railroad only
  (note 11); minor river +3 / +6, breakdown +1, L2. 8.31 gives infantry crossing the Nile without a
  "bridge" as the +8 case. Zones of control do not cross major river or lake hexsides (10.21). In a
  rainstorm all river hexsides need a road or railroad (29.57). Engineers cannot build river crossings
  (23.26). Which hexsides are major or minor is settled only by the printed symbol.
- **Road.** 1 CP non-motorized, 1/2 motorized, breakdown 1/2; cancels hexside costs and breakdown
  (note 6); cancels a wadi (8.41). A road that is printed but not built counts as a track (8.47). Only
  stretches printed as unfinished road can be built into roads (24.51, citing the map terrain key). In
  a rainstorm roads work as tracks (29.56).
- **Track.** Halves the terrain cost and the hex and hexside breakdown values (note 8, 8.46; the errata
  says the printed "1 CP" is wrong and the track halves the hex's terrain cost). The only way for a
  vehicle to go down an escarpment, +8 CP and 6 breakdown points (8.42). Never up.
- **Railroad.** Terrain in hex for movement. Only the Alexandria to Mersa Matruh line works (8.71).
  Unbuilt railroad hexes are ignored (8.47). The Benghazi-Barce line has no effect (8.71, 24.6).

### 3.5 Villages, birs and oases

- No movement or combat effect of their own (8.37 row; 8.48 for oases; 25.12: villages are not
  fortifications).
- **Water:** one well in each major city, village, bir and oasis (52.11). Village and bir wells are
  rolled for and can be depleted and poisoned (52.13, 52.16). Major cities and oases are unlimited and
  cannot be depleted or poisoned (52.13, 52.3). 52.0 says birs are wells.
- **Oases** also give unlimited stores for upkeep (8.48, 52.3) and no pipelines start there (52.3).
- Garrison units stack free in their assigned city or village (9.16). Temporary repair facilities go
  in a major city or village hex (24.85). Air supply flies between major cities, villages or the
  off-map boxes (32.37). Paradrop needs a recognizable feature within two hexes: major city, road,
  railroad, village, air facility or oasis; a bir is not in the list (42.44). Raiders draw water at a
  dump, oasis or bir (27.35). Supply trucks may start in a major city, town or oasis (59.44).

### 3.6 Swamp and heavy vegetation on particular sheets

The rules name no sheet or place for either. The only sheet-specific statements found are that delta
hexes are on map E (29.41) and the delta restrictions in rain (29.58). The errata moves footnote 4 of
chart 8.37 from swamp to major city. Swamp: enter only on a road or railroad. Heavy vegetation: 3 CP
for both movement classes, breakdown 3, L1 against anti-armor and close assault.

### 3.7 Air facilities and fortifications

Air facilities are counters; none are printed on the map except every Cairo hex, Malta and the off-map
bases (24.77, 24.78, 44.12). Fortifications are markers (4.2 shows a fortification marker). The key has
no fortification symbol.

## 4. The printed key (task 2)

Sheet A, n187. Layout as read upright: seven rows of five. Key hexes are about 220 px across; map hexes
are about 188 px. RGB values are bin means sampled from the key itself.

| Label printed | Symbol | RGB |
|---|---|---|
| Clear | plain cream hex | 253,239,189 |
| Salt Marsh | irregular pale green-grey patch, criss-crossed by yellow lines like cracked mud | patch 230,217,138; lines 232,200,40 |
| Desert | flat solid mustard fill with a wavy lower edge | 220,176,24 |
| Rock/Gravel | cream hex filled with small yellow outlined ovals (pebbles) and dots | ground 253,232,168; outlines 217-230,186-200,87-103 |
| Rough | one flat khaki tone, with irregular cream gaps | 181-186,156-162,84-89 |
| Mountain | two tones: a dark olive-brown core inside a lighter rim; the rim is the rough colour | core 163,138,44; rim 188,164,90 |
| Heavy Vegetation | a curved cluster of small bright yellow blobs with small blue-green specks, stippled, cream showing through | 217,198,38 and 228,200,26; darker 200,187,38 |
| Delta | flat olive green | 202,190,83 |
| Swamp | cream hex with thin green parallel line segments and small comb-like tufts | lines 200,196,139 |
| Sea | flat light blue | 149,196,217 |
| Coast | hex part sea, part cream, with a darker blue coastline | |
| Port | white anchor in a white circle on a sea hex | |
| Major City | cluster of small blue-grey rectangular blocks | 120-134,137-150,138-153 |
| Village/Bir. | one solid teal dot, about 30 px across (one sixth of a hex), off centre | 88,165,184 |
| Oasis | three teal palm trees on a small teal pool, about half a hex wide | 91-119,166,167-183 |
| Road | two thin parallel solid dark lines | 115,109,89 |
| Unfinished Road | two thin parallel dashed lines | |
| Track | one thick dashed dark line | 108,103,87 |
| Railroad | solid teal line with short cross ticks | 106-118,164-166,168 |
| Unfinished Railroad | teal ticks on a broken or dotted line | |
| Ridge | mustard-brown band with speckled edges on **both** sides of the hexside | 164-166,139-140,44-52 |
| Escarpment | **dark grey** solid band along one side of the hexside, grey speckle fading away on that same side; the other side clean | 103,101,89 |
| Slope | mustard-brown solid band along one side of the hexside, speckle fading away on that same side; the other side clean | 167,138,41 |
| Wadi | soft pale green band following the hexsides | 166,184,132 |
| Border | plain hexside lines, nothing else visible in the scan | 149,135,105 (the ordinary grid colour) |
| Airfield | teal open triangle-like sign with crossing strokes | 90,163,184 |
| Flying Boat Basin | the same sign in black with a small anchor | 85,73,58 |
| Flying Boat Alighting Area | black anchor over two crossing strokes | |
| Major River | wide light-blue band along the hexside with a darker blue edge line; about 22-24 px wide | 151,197,217; edge 89,164,199 |
| Minor River | narrower, paler, wavy blue band that wanders off the hexside; about 13 px wide | 156-165,199-200,215-217 |
| Training Area | three black soldier figures in a hex | |
| Off Map Airbases | two boxes holding the airfield and flying boat basin signs | |

Direction of slope and escarpment: in the key the band and speckle lie wholly on one side of the
hexside. 8.35 says that side is the down side. The band lies inside the lower hex.

## 5. Map evidence (task 3)

Sheet colours differ a little. Clear is about 253,239,189 on A, 245-249,228,169-186 on B, 248,229,170
on D and 244,229,183 on E. Classify relative to each sheet's own clear, not by fixed RGB.

### 5.1 Places visited

| Place | What is printed | Reading by the key |
|---|---|---|
| D3905-D3908, D3809-D3811 | One flat brown tone (171,147,74; no darker core) with cream gaps. Along the south hexsides, inside these hexes, a darker mustard band (168,133,28) with speckle fading north. | **Rough** fill plus **slope** hexsides, down side in these hexes. Not mountain. |
| B rows 53-57, columns 5-18 (Jebel Akhdar) | Large dark core (171,139,40) surrounded by a lighter tone (189,163,90). The lighter tone also covers wide areas on its own (for example B5707-B5712, B5308-B5311). | Dark core = mountain. Lighter tone alone = rough. Hexes on the boundary hold both. |
| C4508-C4516, C4608-C4615 | Brown band with speckle on both sides of the hexsides, ringing each hex. | **Ridge** hexsides. |
| C4711-C4715 | Coastal hexes, mostly sea. The land strip is filled by a mustard band on the north side of the 47xx/46xx hexsides. | **Slope** ink, down side north. Not mountain. Land terrain under the band cannot be seen. |
| B4405-B4810 | Yellow pebble pattern; thick grey-green wadi bands along hexsides; small khaki blobs in otherwise clear hexes (B4611, B4512, B4614, B4516). | Gravel confirmed. Wadi confirmed. The blobs are rough covering a small part of a hex. |
| A0112-A0114, A0211-A0213 | Pebble pattern. A0214 and A0115 show cracked pale green. | Gravel and salt marsh confirmed. |
| D1326 area (Great Sand Sea) | Flat solid mustard. | Desert confirmed. |
| D rows 16-22, columns 16-30 (Qattara) | Cracked pale green. Along the north edge a dark grey band and grey speckle lying inside the southern hexes (for example D2224, D2225, D2226). | Salt marsh confirmed. Escarpment, down side south. All grey. |
| D2223, D2120 | A small two-tone blob (dark core, lighter rim) in a mostly cream hex. | Mountain symbol covering well under half the hex. |
| E delta | Flat olive green (198,194,103). The same olive follows the Nile valley and fills the area south of the lake at E0721-E0827. | Delta colour. It is not confined to the delta proper. |
| E4020-E4022, E3923-E3926, E4024, E4025, E4123, E4124; E3311, E3312, E3412, E3414, part of E3413 | Cream ground with fine green dashed hatching (185,186,135). | **Swamp.** The data has several of these as salt marsh. Hex list read at overview zoom; needs an exact re-read. |
| E2316-E2319, E2416-E2418, E2218, E2219 (Wadi Natrun) | Cracked pale green, with one continuous brown speckled ring round the group. | Salt marsh, as 8.41 says, inside a closed ring of slope or ridge hexsides. |
| A5131, A5231, A5232, A5333 | Clusters of small bright yellow blobs (213,196-198,41-53) with green specks (198-202,188-197,54), stippled, covering about a third of each hex, lying against a grey escarpment band. | **Heavy vegetation.** |
| A5032, A5033, A4932, A5134 | Dark core 154,131,44 inside a rim 172,151,87. | Mountain, as read. |
| A12xx columns 27-31; B03-B08 around Jalo | Flat mustard with an irregular edge. | Desert. The `v` cells here are hexes cut by the desert edge. |
| B0904, B0807, B0808 | A closed ring of brown speckle round a single hex, speckle on the inside. | Slope hexsides on all six sides, the enclosed hex on the down side. |
| A5534; E3818, E3919 | A flat mustard blob (A: 202,166,38; E: 214,169,23), not stippled. A5534 also has a village dot and a road. | Nearest key match is desert. **Undetermined**: could be a differently printed patch of something else. |
| C3618-C4122 | A thick teal dotted line along hexsides. | Presumably the "Border" of the key, but the key swatch shows no dots. **Undetermined.** |

### 5.2 Villages, birs, oases, cities

- **Villages and birs** are a teal dot with the name in teal upright type. Seen: Charuba B4810,
  Giarabub C1014, Sidi Omar C3618, Sidi Barrani C4131, Bir Hacheim C4102, Bir el Sheferzen C3419 (the
  summary table spells it Bir Scheferzen), Bir Victoria E2520, and many more that are not in
  `locations` (Augila near B0707, El Ergh near B0712, Knightsbridge C4303, Fort Capuzzo, Sidi Azeiz,
  Buq Buq, Sidi Suleiman, Libyan Omar, El Adem, Sidi Rezegh, Gambut, Acroma, Maddelena, El Garib, El
  Ebia, Teonis, Maraua, Tolmeta, Er Regima, Wadi Natrun, Jebel Hamzi, Kafr el Douwar).
- A bir is drawn exactly like a village. Only the name ("Bir ...") tells them apart. The rules treat
  them alike except in 42.44.
- **Oases** are the palm symbol with the name in bold italic teal. Seen: Jalo B0513, Siwa C0127, one
  with a name ending "Al Thed" at C0224, an unnamed palm at C0130, and El Al Eqs at C0233. The palm
  "near D0201" is the C0233 palm, on the half hex left of D0201. Giarabub is a dot, not a palm.
- **Sheet E also has black dots with black names** (Idku, Dekheila, Amiriya, Heliopolis) next to teal
  ones (Kafr el Douwar, Bir Victoria). The key shows only the teal dot. **Undetermined** whether a
  black dot is a village.
- **Major city**: blue-grey block pattern. Seen at Tobruk C4807, Alexandria E3613 and E3714, Cairo
  E1730, E1830, E1831, E1930, E1931. City names are bold black.
- **Port**: the anchor sits in the adjacent sea or coast hex (Rosetta E4120, Aboukir E3815, Sollum
  C4022, Tobruk).
- **Training area**: soldier figures with "CMNWLTH" at E3212, E3512, E3613, E3714, E3815 and the Cairo
  hexes; with "AXIS" at Tobruk C4807.

### 5.3 Search for heavy vegetation

A block scan (image at quarter scale without smoothing, 48 px blocks, at least 30% of pixels with
R 180-242, G 170-216, B under 85, R minus G under 30, few pale-green pixels, at least two green-dominant
pixels) finds the key swatch and the A5131-A5333 patch. On sheet A its only other hits are in the
printed charts in the sea. It finds nothing on B, C, D or E. The scan has one known positive only, so
small or differently tinted patches on B-E cannot be excluded.

### 5.4 Rivers

Delta channel bands measured 26-28 px across (E3828/E3829, E3729/E3730), matching the key's major
river. I did not find a clear minor river example. The two hexsides the data has as minor river
(E3614/E3615, E3828/E3929) were not confirmed: at E3828/E3829 the band is major width.

## 6. Conclusion table (task 4)

| Previous code | Verdict | Evidence |
|---|---|---|
| clear | Confirmed | Key "Clear" 253,239,189. |
| gravel | Confirmed | Key "Rock/Gravel", pebble pattern; B4706-B4716, A0112. |
| desert | Confirmed, with a caveat | Key "Desert" 220,176,24; D1326, A1229. Caveat: `v` is mapped to desert but includes heavy vegetation at A5131 and A5231. |
| rough | Confirmed | Key "Rough" flat khaki; B5709, B5310. |
| mountain | Colour confirmed; many hexes wrong | Key "Mountain" is a dark core with a rough-coloured rim. The core ink equals the slope and ridge ink. Right at B5513, A5033, E1121. Wrong at D3905-D3908, D3809-D3811 (rough plus slope) and C4711-C4715 (slope ink). The other C and D mountain hexes were not each checked. |
| salt marsh | Confirmed for the cracked pattern; wrong where the print is green hatching | Key "Salt Marsh"; D2125, E2317. The hatched hexes on E are swamp (section 5.1). |
| delta | Confirmed as a colour | Key "Delta" 202,190,83. Olive also occurs along the Nile and near E0725. `maps.R` turns `l` outside sheet E into desert; only one such cell exists (A5715, in the key area, already filtered out). |
| escarpment | Confirmed, description corrected | Grey band and grey speckle on the down side. No brown. Key, D2224-D2226, 8.35. |
| slope | Confirmed | Brown band and speckle on one side = down side. Key, D3906, 8.35. |
| ridge | Confirmed | Brown on both sides. Key, C4512-C4514, 8.35. |
| wadi | Confirmed | Key "Wadi" green band; B4707-B4716; 8.41. |
| major river | Confirmed as a symbol | Key; E3828/E3829 at 26-28 px. The 6 major river sides on sheet C in `map_sides` are suspect: I saw no river on C. |
| minor river | Undetermined | Key shows a narrower wavy band (about 13 px). No certain example found on the map. |
| road | Confirmed | Key double solid line. The key also has "Unfinished Road" (double dashed), which matters for 8.47 and 24.51. Whether the reader separated the two is not stated. |
| track | Confirmed | Key single thick dashed line. |
| railroad | Confirmed | Key teal ticked line. The key also has "Unfinished Railroad", which 8.47 says to ignore until built. |

### Printed symbols the previous reading did not handle

| Symbol | How to detect | Examples |
|---|---|---|
| Heavy vegetation | Stippled cluster of bright yellow blobs (about 213,197,45) mixed with green specks (about 200,190,54) on cream; about a third of a hex; not a flat fill. Distinguish from desert (flat, R minus G about 40) and from salt marsh (pale green ground). | A5131, A5231, A5232 (also A5333) |
| Swamp | Cream ground with fine green dashes in parallel rows, about 185,186,135; rows run east-west on the sheets. No yellow lines. | E4021, E3924, E3311 |
| Village | Solid teal dot about 30 px (one sixth of a hex), name in upright teal type nearby. | B4810 Charuba, C4131 Sidi Barrani, C1014 Giarabub |
| Bir | Same dot; name begins "Bir". | C4102 Bir Hacheim, C3419 Bir el Sheferzen, E2520 Bir Victoria |
| Oasis | Teal palm trees about half a hex wide; name in bold italic teal. | B0513 Jalo, C0127 Siwa, C0233 El Al Eqs |
| Major city | Blue-grey small blocks filling part of the hex; bold black name. Already taken from `locations`, not from the scan. | C4807, E3613, E1830 |
| Port | White anchor in a white ring on blue, in the neighbouring sea or coast hex. | E4120, E3815, C4022 |
| Training area | Three black soldier figures, with "CMNWLTH" or "AXIS" under them. | E3212, E3512, C4807 |
| Unfinished road | Double dashed thin lines. | About C3924-C3927 toward Buq Buq; about C0227-C0627 north of Siwa; C4130 west of Sidi Barrani (hexes approximate) |
| Unfinished railroad | Teal ticks on a broken or dotted line (key). | Teal ticked lines run on sheet C from Tobruk south-east and past Fort Capuzzo. I did not determine which stretches are the finished and which the unfinished symbol. |
| Border | Thick teal dotted line on hexsides. | Runs from about C3618 north through C3719, C3819 and C3921 to C4122 (hexes approximate) |
| Lake | Blue fill inside the land with a darker outline. Lake hexsides block zones of control (10.21). | E0821-E0823, E0924; lagoons at E3717, E3718 |
| Black dot with black name (sheet E) | Dark grey dot, same size as a village dot. Not in the key. | Idku (about E3817), Dekheila E3512, Amiriya (about E3312) |
| Closed slope ring | Brown speckle on the inside of all six sides of a hex or group. | B0904, B0807, E2316-E2319 |
| Airfield, flying boat basin, alighting area | Teal or black signs as in the key. Not seen in the land areas visited. 24.77, 24.78 and 44.12 say only Cairo, Malta and off-map bases are printed. | Not located |
| Fortification | No printed symbol. Markers only. | None |

## 7. Notes for whoever re-reads the map

- Tell mountain from slope or ridge ink by shape, not colour. Mountain is an irregular dark blob with a
  lighter rim inside the hex. Slope and ridge ink is a band that follows a hexside and breaks into
  speckle.
- Tell escarpment from slope by colour: grey against mustard-brown.
- The `v` code needs a visit to each cell. Counts of lines containing it: A 7 lines, B 6, C 4. Most are
  desert-edge hexes; A5131 and A5231 are heavy vegetation. A5232 is coded `m`.
- `hex_codes` in `data-raw/maps.R` has no code for heavy vegetation or swamp. Both are in `terrain`.
- Partial terrain is common: thin salt marsh across D0504-D0508, small rough blobs, small mountain
  blobs. The governing-terrain decision (section 3.2) changes many hexes.

## 8. Open questions and decisions needed

1. **Which terrain governs a mixed hex for movement, breakdown and stacking?** The rules are silent.
   Candidates in section 3.2. 14.33 and 15.35 cover combat only.
2. **Border.** Is the teal dotted line the key's "Border"? The key swatch shows plain hexsides. No rule
   read gives a border any effect; `region` in `map_hexes` is by sheet letter.
3. **Black dots on sheet E.** Village or not?
4. **Flat mustard blobs** at A5534, E3818, E3919: desert by colour match, unconfirmed.
5. **Minor rivers.** No certain printed example found.
6. **Olive outside the delta** (Nile valley, E0721-E0827): the key gives one olive terrain, "Delta".
   29.41 and 29.58 speak of delta hexes on map E. Whether these hexes are "delta" for those cases is
   not stated.
7. **A second key** on the chart pages was not looked for (section 2).

## 9. Side findings

- Case 4.1 (scan, page 7) says hexrow 01xx of a sheet overlays hexrow 39xx of the sheet before it. The
  printed grids overlap by the last two digits (xx34 on xx01), as the brief says. The case text does
  not fit the printed numbering. Not resolved here.
- The map prints "Bir el Sheferzen"; the summary table and `locations` have "Bir Scheferzen".
- 8.35 has a small side-view drawing of slope, ridge and escarpment in the rulebook (page 14).

## 10. For the orchestrator

- Nothing to merge but this file.
- Suggested follow-up tasks: re-read every "mountain" hex against the shape test; re-read sheet E
  coast hexes for swamp; add heavy vegetation and swamp codes; read villages, birs and oases from the
  sheets (dot and palm positions, names); separate finished from unfinished roads and railroads.
