# sandfront (development version)

## Attached units move with their parent

* A truck unit attached to a unit moves with that unit in the movement segment and no longer by itself in the truck convoy
  phase (8.18, 8.98, 53.21). Before, `move_unit()` checked attachment only for combat units, so attached trucks, ground
  support units and replacement points drove off alone and stayed recorded with a parent in another hex.
* The same holds for every other way to move one unit: `rail_move()`, `off_map_move()`, `move_by_sea()`, `fly_mission()` with a
  unit aboard, `sail()` with commandos, `move_raider()`, `squadron_tow()`, `leave_vehicles()`, `retreat_before_assault()` and the
  trucks of `march_prisoners()` (19.12, 19.13). An attached unit is detached first; `rail_move()` still takes it when its
  parent goes along.
* `attach_unit()` and `detach_unit()` move truck units to and from a unit in the reorganization segment only, and none leaves a
  unit at cohesion -5 or worse (8.97). `detach_together()` still takes trucks along with a unit that is detached in movement.
* `intercept_convoy()` and `raid_hex()` do not take trucks attached to a unit for a truck convoy (27.57, 27.59).
* `split_trucks()` refuses trucks of the other side, and `motorize_supply_unit()` takes points from a truck counter only: from
  a unit it passed by the limits on detaching trucks (8.97, 59.66).

## Open points

* Fourteen open points that functions read were taken up again: read on the page images of the
  rulebook, searched in the play-through video, the forum threads and the Vassal module, and
  each reading played on built states and scenario set-ups to see whether it leaves a part of
  the game dead or contradicted. `rulings()` gives the basis of each.
* F150 is settled by the print (46.0: the planes flak destroys are determined at random) and
  F120 by the printed combat example (forward guns that did not assault lose all the same);
  both are `verified`, reading A.
* The default of F122 is now B: the loss for lack of stores (51.22) is rounded for the units of
  a hex together. Rounded for each unit the printed steps of 2% and 4% could take a point
  from no unit of the order of battle.
* The default of F132 is now B: `prisoner_care()` charges one stores point for every five
  prisoner points or part of five (28.15). With full fives only, prisoners held in groups of
  one to four were never fed.
* F75 keeps reading A and is `inferred`. The other eight stay open, with what was searched and
  played added to their basis.

## Units out of play and units apart from their parent

* An order that names a unit that is eliminated, withdrawn or not yet in play is refused (19.62), and as the target of a
  barrage or a bombardment from the sea such a unit is refused by 12.22. Before, some 35 functions, `move_unit()`,
  `close_assault()` and `fire_barrage()` among them, carried the order out. `return_unit()`, `return_squadron()`,
  `rebuild_headquarters()` and `absorb_replacements()` still take the units they bring back.
* A unit attached to a parent in another hex counts its own stacking points (9.21, 19.13): `stack_points()` gave 0, so that a
  hex could pass its limit (9.14) unnoticed, as after a retreat before assault under reading A of F113. The same holds for
  shells (9.26), the size of the units in an assault (15.53), morale (17.1), cohesion and the allowance of the formation.
* `bombard_from_sea()` refuses friendly units (12.31), units out of play and units that no barrage may aim at (12.22).

## Readings of open points

* Under reading B of F114 a strength point fires at one target group in a step and pays for one firing (46.0, 50.2); before it paid
  for every group. `allocation` takes whole strength points, points spent on one group are gone for the next order of the step, and
  the simulated player divides its flak.
* Reading B of F75 swaps the names of the two groups of supply units of 63.82 and nothing else; before, 10 units and 2 dummies
  could not be placed.
* `add_planes()`, `random_player()`, `reenact_order()` and the arrival of planes (34.87, F85) follow the rulings of the game when they are called directly.

## Chariot raid

* `plan_chariot_raid()` refuses a raid in the two scenarios of El Alamein (63.5) and one whose seventh stage comes after the end of the
  scenario (30.42).

## Set-up

* `place_setup()` attaches the two tank battalions of Operation Crusader only to an Italian infantry division (62.41). A hex with
  the armored Ariete Division was accepted before; the simulated player never chose it.

## Construction

* Nothing is built in an enemy zone of control, also when a friendly combat unit stands in the hex (24.36, 24.44, 24.55, 24.65,
  24.73, 24.87, chart 24.17). 10.26 lifts the zone for movement only; before, `begin_construction()`, `start_project()` and
  `build_dump()` let a friendly unit lift it for the work too.
* `build_dump()` takes a unit with a strength point (24.9), and refuses a dummy that would pass half of the real dumps in play
  (chart 24.17). Whose dumps count is open point F219.

## Assignments

* The 104th and the 155th Regiment no longer pass to the 21st Panzer Division by themselves. The player may assign them with
  `assign_unit()` in November 1941 or not at all (19.24, notes of the unit sheets); the I/75 Artillery becomes the II/155 with
  the 155th. Outside that month neither shift is made, also with a `limit` given.
* The set-ups follow the assignments they print: the 4th Armored Brigade starts Operation Crusader independent and the 22nd
  Armored Brigade in the 7th Armored Division (62.31), and the 104th Regiment starts The Last Chance and The Long Retreat in
  the 21st Panzer Division (63.41). `setup_notation()` gives such an entry as `now`.
* Every rule case that had a test of only a part of it has one of the rest.

## Air missions and movement

* `drop_bombs()` refuses a night mission over a hex while a regular mission there has still to bomb or strafe (41.44);
  before, the regular one was lost.
* `fly_mission()` with "strafe and bomb" takes the infantry, armor or convoy it strafes as the target of its bombs (41.12);
  before, the bombs were refused over the target.
* `fly_mission()`, `assign_scramble()`, `abort_mission()` and `reassign_planes()` take whole planes only (37.15).
* `move_unit()` moves a raider by the rules of `move_raider()`: it may be spotted next to the enemy and never passes its fifty
  points (27.37, 27.41, 27.43); before, neither limit held there.
* `move_unit()` refuses a place that is no hex of the map (8.13) and names `off_map_move()` for the boxes.

## Retreats

* Units that leave a hex are weighed as they count in the next one. A garrison, or an anti-aircraft unit of a city, stacks free only in its
  own place (9.16), and its weight was taken there, so the garrison of Tobruk retreated with 15 points into a clear hex that holds 6
  (9.35). The same weight is now used in retreats, moves on a road (9.33), reactions, rail and sea moves and by the simulated player.
* A defender's retreat that the player leaves to the game no longer ends in an empty hex that holds less than the stack
  (9.35). Only hexes with units of the side were counted before, so eight stacking points could go from a major city into a
  clear hex and stop the next movement phase (9.31). Such a stack now goes in parts, as before a full hex.

## Abstract supply

* The monthly loss of motorization points (32.57) comes from truck units first, those off the map before those on it, and only then from
  units that carry their own. The owner may take it from anywhere in the area; it was taken in the order of the unit numbers, which
  put battalions on foot in the middle of a march while loose points stood in Tripoli.
* In a close assault each counter takes its ammunition once (32.21). A headquarters took the points of all units attached to it and
  each of them took its own again, so a division needed about twice its share and was refused with a supply unit beside it.
  `spend_abstract_ammunition()` has the argument `attached` for it.

## Historical reenactment

* A script can name the side that moves first in a stage (`first.csv`); the holder of the initiative chooses it (7.15). On 16 September 1940
  the Commonwealth moves first, so that Sidi Barrani is empty when the 1st Blackshirt Division comes, and on 7 February 1941 the Axis, so
  that the columns at Beda Fomm give up before the march on El Agheila. The holder always moved first before.
* A formation that stands where another is sent in the stage leaves first, and none stops in a hex that another is to reach where it has another
  as near (9.2). A formation that takes lorries of the enemy in its way goes on with the points it has left (10.29).
* A unit that leaves its formation for a row of its own takes the truck points it lacks from the headquarters, where the formation can
  spare them (8.96, 8.97).
* A truck unit that sets out for a far hex takes the next nearest hex on its way when it cannot pay for the nearest (8.98, 9.33); one with 64
  points stood in Alexandria through January 1941. A large formation that is to march within eight stages keeps the supply units with the
  fuel for two marches beside it (32.16, 32.24).
* A supply unit sets out for a large formation four stages before its long march and goes ahead of it two stages before, and closes up when the
  script has a storm for the next stage (32.16, 29.6). A formation takes along the truck points for the units that are to go on alone (8.96).
* A truck unit takes the way round when the road out of Cairo is full over many hexes (9.33); 65 lorry points stood in the delta from
  5 January 1941 on while full supply units waited at the railhead for the points to move them (32.32).
* A supply unit that went ahead of a formation belongs to it until its marches are done (32.16); one was called back to Tobruk while
  19th Australian Brigade stood without fuel before Derna. The fuel of all units that set out together counts, and a part that leaves a
  formation counts without it (32.24), so that the full supply unit goes along and not the half-empty one.
* The Axis moves first from 29 January to 5 February 1941 (7.15): 60th Sabratha Division leaves Derna ahead of the Australians and no longer
  holds the road between them and their supply unit. A formation without a way round a full road goes beside it (9.33).
* A formation that leaves another behind takes along a truck point for each two hexes of its way against breakdown (8.97, 21.0).
* The strength table holds the 28 Matildas of 7th Royal Tank Regiment at Nibeiwa (21.38); breakdown rolls left it half of them.
  The garrison of Nibeiwa gives itself up on 9 December (17.5), as those of Sidi Barrani, Bardia and Tobruk do; surrounded, it had held for three stages.
* Where the way of a formation is too long for its supply unit, that goes with another unit from the same hex to a place within reach (32.16, 32.33);
  a formation with parts in two assaults goes up to the nearer enemy (10.2). The attack on Sidi Barrani in the dust storm had stood without ammunition.
  The garrison of the Tummar camps gives itself up on 10 December (17.5).
* A few points do not attack a camp alone when the units beside them have no ammunition in reach (32.21).
* Weather rows (29.61) from the sources: dry on 21 and 25 January and on 2 and 5 February 1941, heavy rain from 26 to 28 January.
* A supply unit goes ahead also when the enemy still holds the goal, toward the nearest open hex (10.29), and only when those that stay hold the
  ammunition for the assaults at hand (32.21). Near the enemy it stops beside a unit of its own side, or in the hex farthest from the enemy
  (32.13): one was taken on the road by which 60th Sabratha Division left Derna, and 19th Australian Brigade stood without fuel.
* A supply unit no longer goes along with one unit of a row (32.33) while another that moves later draws its fuel there (32.24).
* The breakdown rolls (21.38) leave the 11th Hussars the armored cars with which they fought at Msus, on the way to Barce and at El Agheila
  (Long XI, Playfair XIX). The sources give no number, so the script holds the least that a unit in combat needs, one point.
* The 11th Hussars have rows of their own for Sidi Saleh and for El Agheila on 8 February; the columns at Beda Fomm have until 7 February.
* 9 December 1940 has rows for its weather (29.61), as 10 December has: the dice sent the dust storm a stage early and cut the supply of the
  attack on Tummar. 62nd Marmarica Division has a row of its own for Halfaya, so that it goes on when 63rd Cirene leaves for Sofafi.
* The Support Group holds the way out of Tobruk to the west from 14 to 22 January 1941 (Long IX, Playfair XV): 1st King's Royal Rifle Corps
  and 4th Royal Horse Artillery stand there with a zone of control (10.11). 61st Sirte Division had left the port around the open side.
  From 25 January they go to Mechili, as ordered then (Long X).
* 19th Australian Brigade stands on the heights above Derna, east of the wadi (Long X). From the hex on the far bank its zone of control
  (10.21) shut the coast road by which the garrison left on 29 January.
* The simulated player names the units that absorb the losses of an assault (15.83) where one stands at its last strength point and another
  row still needs it: the last armored cars of the 11th Hussars fell at Beda Fomm beside a full battalion.
* A unit that sets out is not attached to a formation that has the same goal but still waits (19.12).
* A formation that the script lets give itself up later in the stage is not assaulted before, which could drive it off (15.82, 17.5). A unit that
  has marched off on a row of its own is not called back by an older row of its formation.
* A row that waits for a march or a surrender begins in the stage in which that is done.
* An assault row is done in the stage in which the place stands empty, also when the garrison gave itself up after an assault that was held.
  The assault on Bardia lasts to 5 January, and the 1st Libyan Division is attacked up to the stage in which it surrenders (Playfair).
* The continued script of `reenact_game()` runs from the approach march of December 1940 to El Agheila. The scripted
  player uses more of the game for it: supply units that move are filled from those that stand in their hex (32.15) and drive
  back to a store when they are empty (32.33); attackers keep ammunition for two assaults (32.21); lorries set out for a
  formation up to twelve stages before its row, from units that have points to spare and from the battalions of a formation that
  stays (8.96 to 8.98), and bring two points more than it lacks against breakdown, or up to ten where a formation that stays lends
  them (21.0); a formation that is due makes a forced
  march of up to fifteen points when that brings it to its place in the stage, at the cost in cohesion (6.21, 8.17); a unit that has marched too far to pay for
  an assault stays out of it, where the whole assault was refused before (8.17); a formation beside a town that only lorries of the
  enemy hold goes round it, captures them and enters (10.29); units that find no room beside a place clear and take the unguarded
  supply units that feed its garrison (32.13, 32.16); a formation with a long way ahead keeps the fuel for two marches (32.24); a unit with a march of its own is detached
  from its formation (19.12, 19.43), and one that is slower than its formation joins it only near the goal (6.15); marches come
  before approaches, the longest first (9.31, 9.33).
* A script has a new action `bombard`: the ships of the row stay in port until its stage, sail to the target and
  bombard it (30.15, 30.21, 30.25). A `barrage` row is done only when its guns fired; before, a march of the guns was enough.
* The continued script has rows for the return of the British 16th Brigade to Buq Buq, the bombardment of Bardia by Valiant and
  Barham, the artillery at Bardia and Tobruk, the entry into Cyrene on 3 February, the Italian retreat from Derna and Barce
  to Agedabia, and the occupation of Tobruk on 22 January; a march to a place that the enemy has taken ends; the 1st Libyan
  Division leaves Maktila in the night of 9 December
  (Playfair, Long). A superseded move whose units all went through its hex counts as done.
* An assault that takes a place may only drive its garrison out, and five Italian divisions lived on after the day history
  destroys them. Rows with a formation as target finish off the Maletti Group, the 64th Catanzaro Division and, at Bardia, the 62nd
  Marmarica, 63rd Cirene and 2nd Blackshirt Divisions (Playfair, Long); such a row is done at once when nothing is left of the formation.
* In a pause between two operations the supply units of the Commonwealth close up on the formations that march next, up to eight stages
  ahead. An empty one beside a store that is full gives its motorization points to a truck unit, which takes them to a supply unit
  there (32.14, 32.32). A unit does not join its headquarters where the hex has no room for both (9.31).
* The search for the dice of an assault that is to destroy a garrison rates driving it out above any loss; before, Nibeiwa fell
  two stages late. The guns of a `barrage` row are asked again in the phase of their own side when they stand too far off in the other.
  The supply unit of a large formation with a long way ahead no longer follows another one, a supply unit with little fuel that
  no unit draws on goes back to a store (32.33), and one that finds no nearer hex sets out on the cheapest way round. By default the
  game goes on until the patience of the last row has run out.
* A script has a new action `surrender`: units that gave themselves up in history are surrendered to an enemy unit beside them once
  the assault in `requires` has been made (17.5, 17.52). The columns at Beda Fomm use it, where Combe's Force now stands across the road.
* The scripted player sends the truck units of the Axis to the formations of its script that lack truck points as well (8.92, 8.98, 32.54);
  before, only those of the Commonwealth went, and the 60th Sabratha Division walked while 300 points stood at Nofilia.
* Two light truck points of a headquarters motorize the infantry attached to it that was motorized historically (8.96, 32.54), where no truck
  unit gets to it. A company in the salt marsh south of Giarabub had kept every other Italian formation on foot.
* A supply unit with motorization points is kept beside a formation only when the supply units that stay there hold too little (32.16).
* Units that several open rows send against different formations take the nearest one first, and a unit that was detached for a goal of its
  own (19.12) is not attached again to its headquarters in the same phase.
* A formation that waits for a long march gathers fuel for four moves (32.23), and one of its supply units goes ahead on the way when it
  sets out in the next stage (32.16). 7th Armoured Division reaches Msus and Antelat on 4 and 5 February with it.
* An assault row does not send vehicles to a hex from which they may not assault (15.34), and units without ammunition stay out of an
  assault that the others can make (32.21).
* The script has a row for Combe's Force at Sidi Saleh and one for the weather of 4 February.
* A supply unit beside the units that draw on it is no longer sent to a large formation without one (32.16, 32.33); the Australian
  field guns stood without fuel for it and missed the barrage of Bardia.
* A formation shut in by enemy zones of control steps back to go round them (8.3, 10.2), where it stood still before.
* The continued script holds the tanks that Playfair gives 7th Royal Tank Regiment and 7th Armoured Division on some days. A breakdown
  roll (21.3) does not take them below the next figure, at five tanks a point (3.5); before, chance left the regiment one point of ten.
* 1st Libyan and 4th Blackshirt Division, the garrison of Bardia and 61st Sirte Division give themselves up on the days of the sources
  (17.5), once they have been attacked. Until the correction of 32.21 the camps fell because their ammunition ran out too early.
* Row 74 has the Catanzaro Division driven off and not destroyed, since Long finds it at Bardia later.
* 2nd Royal Tank Regiment and 3rd Hussars march with 7th Armoured Division to El Adem, Mechili, Msus and Beda Fomm.
* The random player no longer destroys supply units, closes the railway or blocks a port in a reenactment; history has no such order.
* The scripted Commonwealth player of `reenact_game()` uses the transport of the game for the units of its open rows.
  A formation on foot with more than ten hexes to go takes the truck points it lacks from truck units in its hex and from
  units there that hold more than their own men need (8.92, 8.96, 8.97, 32.53); infantry that was motorized historically
  and has lost its trucks is served first (32.54). Spare points also go to supply units with fuel that stand without the
  30 points to move (32.32), and supply units go by rail to units near the line that are out of supply (32.34). Units join the headquarters they are
  assigned to where they stand with it on the way (19.41), and an assault is ordered without headquarters that have no
  combat unit attached (3.33); before, one such headquarters had the whole assault refused. Truck units drive in the truck convoy phase
  to a formation that lacks points (8.98, 9.29). Units left on foot on the railway wait for the train and ride it west,
  two stacking points a stage (8.72 to 8.75); a larger formation is broken down for it and joined again where its
  headquarters is set down (19.41, 19.43). Before, the lorries stayed with the units they landed with (4.43) and the
  railway carried a random unit. In the continued script 6th Australian Division starts for Bardia on its historical date
  again.
* The one supply unit a side flies in a game-turn (32.37) goes to a headquarters in a village or city within five hexes of
  a unit of an open row that is still under way without fuel or ammunition, and none flies without such a unit. Before, the
  random player flew it anywhere, and whether a camp surrendered for want of ammunition (15.15) hung on that.
* The scripted player of `reenact_game()` goes round road hexes that are full where the ground beside them is closed
  (9.33, 8.37), as the default player does; before, a formation behind the full hexes west of Cairo stood still with
  "no room". In the continued script the assaults on Bardia and Tobruk name 19th Australian Brigade, at Bardia also the British 16th
  Brigade, and are tried by the units at the place where the division is late.
* Units assigned to a scripted formation that stand apart from it as counters of their own (battalions of a brigade,
  divisional artillery) are ordered where the script sends the formation (19.1); before, the division marched and they
  stayed where they landed. The scripted Axis player books the Benghazi lane first for its supply units while no enemy
  unit stands in Benghazi (32.62); before, all landed in the Tripoli box, which a supply unit leaves only by air.
  A follower stops beside the hex its formation is sent to. The search for the dice of an assault ends with the first
  dice that give the outcome of history.
* Units of open rows and their followers are left out of training, which is optional and holds a unit in its hex
  for the stage (17.36, 48.0); the default player trained every unit that could, so battalions that landed in Cairo
  never marched. The way left to a goal no longer leads through enemy zones of control away from the goal (10.2), and
  a supply unit that stands with supplied units of the script is not sent to others (32.16).
* The scripted player of `reenact_game()` now gives trucks to supply units: in the organization phase it attaches the
  medium truck points that stand in a hex to a supply unit there, from several truck units if needed, where the hex
  holds the 30 points a supply unit needs to move (32.32, 59.64). Before, only a single truck unit of 30 points was
  used, and no hex had one. It also plans the drive of a supply unit through minefields as `move_supply_unit()` counts
  it (32.58), and passes over a supply unit with no fuel in its hex (32.24); either one had stopped all supply units of
  a side for whole game-turns.
* `history_script(continued = TRUE)` adds the rows for game-turns 13 to 20 to the script of the Italian campaign: 24
  orders, 9 checkpoints and 4 lines of the front for Bardia, Tobruk, Mechili, Derna, Benghazi, Beda Fomm and El Agheila,
  each with its page in Playfair, volume I, chapters XV and XIX. They are kept apart from the default script, because
  the game does not yet carry most of them out: beyond the frontier the formations stand without fuel in reach (32.3).
  The Commonwealth has two supply units that trucks can move, and the scripted player gives trucks to no other. The
  game's own data also differ from history here, and the rows say where: the 6th Australian Division is near Cairo in
  game-turn 13, the Sirte and Sabratha Divisions come to Tripoli as reinforcements in game-turns 10 and 12, and there is
  no Babini group and no hex named for Beda Fomm.
* The scripted player of `reenact_game()` finds its way round what is in it: it ranks the hexes in reach by the capability
  points of the cheapest way left to the goal (8.3), where before it took the hex nearest in a straight line and stood
  still when none was nearer. Supply units go to a formation of the script that has no ammunition in reach as well as to
  one without fuel (32.21), and a formation that would end its way without either takes a supply unit along from its hex
  (32.33). In the script the 2nd Blackshirt Division marches from the Tripoli box from the first stage (set-up 60.31,
  read on printed p. 27) and a supply unit at Benghazi has trucks to meet it (60.33); the assaults on Nibeiwa, Tummar
  and Sidi Barrani, made by the same tanks on 9 and 10 December (Playfair XIV pp. 266 to 270), take the three stages of
  the week in that order, as a unit assaults once in a stage. With fixed dice 32 of the 39 rows are now carried out:
  Nibeiwa is taken, Tummar and Sidi Barrani are destroyed and the Blackshirt division is at Halfaya. The assault east of
  Buq Buq is still refused: 7th Armoured Division stands next to it without ammunition in reach (32.21), and a supply
  unit alone may not follow into the enemy zone of control (10.29).
* The scripted player of `reenact_game()` approaches within the rules it met: a formation stops in an enemy zone of control
  only where it is going, as it may not go on from there to another hex of a zone (10.2); a brigade or regiment named in an
  assault or barrage moves with the headquarters it is attached to; and a unit in a box off the map is ordered to the map
  with `off_map_move()` (8.83 to 8.86). The script puts the rendezvous of 4th Indian Division south-west of Nibeiwa and its
  way through the gap at Bir Enba, as the official history gives them. With fixed dice Nibeiwa and Sidi Barrani now fall;
  Tummar and the force east of Buq Buq are still not reached.
* `reenact_game()` plays a scenario along a script of what happened. The script is data, read by `history_script()` from a
  folder of the package: one row for each historical order with its date, game-turn, stage, source and confidence, the hex of
  each place, and who held which place when. `inst/history/italian-campaign` covers game-turns 1 to 13 of the Italian
  campaign, from the advance to Sidi Barrani in September 1940 to the fall of Sidi Omar in December. Every order goes
  through `move_unit()`, `fire_barrage()` and `close_assault()`, and the result notes each one the rules refuse with its case.
* With `dice = "scripted"` the rolls of a scripted assault (15.79, 17.4), barrage (12.6) and weather (29.61, 29.7) are searched
  over the faces of the dice for the historical outcome, and `overrides` lists each roll chosen and whether the outcome could
  be reached. With `dice = "live"` they are rolled, and each row follows its decision tree (`requires`, `on_blocked`, `on_fail`,
  `patience`) when play leaves history; `branches` and `measures` say how far.
* `roll_d6()`, `roll_2d6()` and `roll_d66()` hand each roll to a reader of the dice while a reenactment plays. Without one
  they draw exactly as before, so a seed gives the game it gave.

## Rule corrections and new rule functions

* `motorize_supply_unit()` counts heavy truck points as motorization points as well as medium ones (59.63, printed
  p. 26 of the air and logistics rules); it took medium points only. The default player follows.
* Open point F136 is read by the functions: under reading B the Axis player names with the new `rommel_returns_to()`
  the Axis unit to which Rommel returns from Germany; without a choice, and under reading A, he returns to the hex
  he left (31.0).

* Open point F118 is read by the functions: under reading B the vulnerability points that forward guns lose in a
  close assault (15.84) are part of the raw points lost, so the other units absorb only what is left of them; under
  A, the default, the guns lose them on top.

* Open point F122 is read by the functions: under reading B the loss for lack of stores (51.22) is rounded once for
  the units of a side in a hex that lack stores. Each unit loses the whole points of its own share and the points
  the rounding adds go to the units with the largest remainders. Three battalions of 12 points in one hex lose
  nothing after two game-turns under A and one point between them under B.

* Open point F75 is read by the functions: under reading B the two Axis labels of 63.82 are swapped, so the supply
  units called map D dumps may be set up anywhere on maps A to D and those called other dumps on maps A to C. In
  The Long Retreat a supply unit of the map D dumps is refused on map D under A and placed there under B.

* `legal_moves()` no longer bars a headquarters that brings combat units with it from every enemy zone of control
  (10.29). `move_unit()` already took such a formation for what it is, so the list of moves left out hexes that the
  move itself allows, and a division that moves under its headquarters was never shown a hex next to the enemy.
* Open point F150 is read by the functions: `fire_flak()` draws the planes a group loses at random (reading A, the
  one played while there is no ruling); under reading B the owner chooses, and the planes without a rated pilot go
  first, then the pilots of the lowest rating. With two of twelve Hurricanes shot down forty times, the one rated
  pilot went down 8 times under A and never under B.

* Open point F207 is read by the functions: under reading B the Axis holds, when the first step of a scenario game
  is left, every rail hex west of its most easterly combat unit on the maps. In The Last Chance that is a connected
  line of 129 hexes against 4 under reading A, so only under B can the Axis run trains from the start (54.41).

* Open point F127 is read by the functions: under reading B anti-tank and anti-aircraft guns have no transport of
  their own. Their points count as towed guns, so a unit of them moves at the rate of the medium or heavy trucks
  that it or its formation has, and not at all without them. The facts derived from the units of a game are now
  kept apart for each set of rulings as well as for each version.

* Two more cells of the Vassal version are played: its game track disbands the Selby Force in the second stage of
  game-turn 21 (print: third), and its map has the Axis training symbol in the Gabes box and none in the Tripoli box
  (print: Tripoli). Not brought: the squadron withdrawal the module's track shows in game-turn 12 and lacks in 35
  and 39, since the track does not say which squadrons leave.
* Seven units arrive in a game of the Vassal version in the stage in which their piece stands on its game track:
  the 22nd Armoured and 22nd Guards Brigades, the 1st Free French Brigade, the 5th Panzer Regiment with its two
  battalions and the 2nd Machinegun Battalion (ten cells). The dates under point F90, reading A, are read through
  the accessor of `version_overlays`; a ruling for reading B still takes the unit sheets. Only the unit of the piece
  moves: the module has no pieces for the battalions inside the two brigades.
* Six units carry in a game of the Vassal version the stacking points drawn on the module's counters (136th Giovani
  Fascisti Division 5, XV Coastal Defence AA Group 0, 200th and 155th Schutzen Regiments 3, 1st Greek Brigade 3,
  Matruh garrison 2). The stacking points of a counter are read through the accessor of `version_overlays`.

* One more cell of the Vassal version is played: its counters give the ground support units of the USAAF a capability
  point allowance of 25, the print 30. The allowances of ground support units are read through the accessor of
  `version_overlays`, and the facts derived from the units of a game are kept for each version apart.

* Two more cells of the Vassal version are played. A game of `version = "vassal-2.1.0"` starts the port of Tobruk at
  level 5 in the Italian campaign (the package plays 2 under ruling F69; a ruling on F69 still goes on top of the
  version), and sets up the 2nd South African Division of Operation Crusader in C3522 where the print has C3532
  (62.31). The starting level of Tobruk and the places of the set-up lines are read through the accessor of
  `version_overlays`.

* A version of the game can now differ from the print in a cell of a table, not only in a reading. `version_overlays`
  lists such cells with the value of the print that each replaces, and the functions read the table through one
  accessor that lays the cells of the version of the game over the base; it stops when the print value named is no
  longer the one in the table. The first cell is the flak of the Tripoli box, 26 points in the print and 25 on the map
  of the Vassal module: a game of `version = "vassal-2.1.0"` is set up with 25. `versions()` counts the cells, and the
  hash of the rules of a simulated game covers them.

* Two more open points are read by the functions. Under ruling F128 the Commonwealth plans its production eight
  game-turns ahead (reading B, 48.0) or two (reading C, 5.2) instead of the four of the erratum to 20.72. Under F148
  reading B the two stages in Alexandria after a bombardment come on top of the stages in port that the time in action
  asks for (30.16, 30.25); without a ruling the same stages serve both, as before. The defaults are unchanged.

* Two more open points are read by the functions. Under ruling F120 reading B forward guns of the phasing player that
  took no part in an assault take no vulnerability losses (15.84, 12.17). Under F162 reading B a ground support unit
  owes fuel and water at the strategic maintenance too (35.14). The defaults are unchanged.
* The Axis runs trains on the captured railway in the naval convoy stage, once a game-turn (54.43). `rail_supplies()`,
  `rail_move()` and the simulated player did so in its truck convoy movement phase of each operations stage. The case, read
  again on the scan, says "Convoy Stage", and everywhere else a convoy stage is the naval one. The print does not settle it
  beyond that word, so ruling F206, now read by the functions, has reading B as its default, and reading A keeps the earlier
  behaviour. The simulated Axis player now sends its train to a dump on the line, and no more than fits there; before, the
  order was refused where the easternmost hex had no dump. Found in Valefisk's published errata to his play-through video.

* Three more open points are read by the functions. Under ruling F124 reading B a battalion attached to a force it is
  not assigned to uses the morale of that force (17.1). Under F126 reading B the light tanks of 16.11 count as recce
  for the -1 on the patrol survival table (16.33). Under F161 reading B an interrupted stage of training starts the
  count of training stages again (17.33). The defaults are unchanged.

* Two more open points are read by the functions. Under ruling F121 reading B every headquarters survives the loss of
  its own points as a non-combat headquarters, not only one whose points were guns or vehicles (3.34, 19.63). Under
  F151 reading B a pinned battalion holds the other units of its formation from anti-armor fire and close assault
  (12.44). The defaults are unchanged.

* Three more open points are read by the functions. Under ruling F62 reading A a unit draws on the cargo of every truck
  in its hex, not only on first line trucks (49.16, 50.15). Under F134 reading B the line from Benghazi to Barce
  carries water for the Commonwealth (52.22). Under F143 reading B any barrage meets the duty to attack (10.31).
  The defaults are unchanged.

Corrections found by comparing the package with sandfront-cna and with SPI's 1979 errata sheet.

* The two game-turn record tracks printed on maps D and E were read box by box and compared with the reinforcement schedules (charts 4.43a and 4.43b): 174 of 186 entries agree. Where they differ the schedules stand, as before; two of the twelve differences are SPI's errata of 1979.
* The Axis forms ad hoc anti-tank batteries from game-turn 75 (19.8). Case 19.8 gives no date; box 75 of the Axis game-turn record track on map D does. `augment_anti_tank()` refused nothing before that date.
* The battery with the 21cm howitzer is the 1/902 Artillery Battery, with the figure 1, as its unit sheet, the schedule and the counter print it; the sheet data had the Roman numeral. The note of chart 19.33 prints "28th" Sonderverband for the 288th; the data now says so.
* Operation Crusader: the Commonwealth has the off-map air facilities that 62.33 lists. Kabrit and Port Said are as chart 36.53 prints them, Abu Seier and Fayid serve one squadron each. All five fields took nine squadrons. New open point F218: Ismailia, Deversoir and Ethiopia, which 62.33 does not list, are not there (reading A, the default) or stay as the chart has them (reading B).
* `simulate_game()` sets up a game without logistics and air as well: the supply units and motorization points that the scenario leaves to the players are placed by `setup_player()` (59.62, 59.63, 59.65, 59.66). Before, they stayed in their pools, so six Axis supply units of "The Italian Campaign" and every motorization point were missing from such a game. Games with `logistics = FALSE` and `air = FALSE` play differently from before with the same seed.
* Rulings F131 and F145 are read by the functions. F131 (30.36): under A, the default, a ship under repair sails only above half of its gun rating; under B `ship_may_sail()` lets it sail at exactly half. F145 (18.24): under A every fire of a unit released from Reserve II earns the disorganization point, return fire included; under B only fights that its side starts as the phasing player.
* Rulings F135 and F153 are read by the functions. F135 (8.74, 8.75): under A, the default, a rail move passes friendly units that stand on the line; under B `move_by_rail()` refuses it. F153 (41.91, point 3): under A a unit pinned from the air may not leave the enemy zone of control it was in when pinned; under B any enemy zone it is in when it wants to move.
* Rulings F123 and F146 are read by the functions. F123 (12.11): under A, the default, an anti-tank unit takes no back position; under B `set_position()` places it back. F146 (26.26, chart 8.37 note 13): under A a defender in a minefield that the attacker laid gets no column shift; under B it gets one, in close assault and anti-armor fire.
* Ruling F116 (38.35, note to chart 38.37) is read by `ready_planes()`: under A, the default, the nation of the planes sets the modifier of the refit die; under B that of the ground unit that refits them.
* Light trucks take the extra breakdown point of chart 54.2 on a track too: the note of the chart, read on the scan, gives it to light trucks that are not moved along a road, and its example moves along a track. Open point F152 is settled as B on the print (it was open and played as A, because the stored note said "off-road"); A stays a reading a game can be set to. With the same seed the first stage of "Graziani's Offensive" gives the light trucks of other units 22 such points instead of 8.
* Ruling F119 (15.84(b)) is read by `close_assault()`: under A, the default, forward anti-tank guns take the vulnerability losses as forward artillery does; under B artillery alone takes them.
* Terrain effects chart 8.37: note 12, which gives armor targets the benefit of a fortification only in a major city, is printed on the three barrage shifts alone. `anti_armor_shift()` applied it to anti-armor fire as well, so that a fortification outside a major city never shifted anti-armor fire; it now shifts one column at level 1 and two at levels 2 and 3. Note 11 of the major river is printed on the motorized cell, as the functions already had it.
* Chart 32.66 gives the bomb points for the westernmost hexrow that a qualifying Commonwealth division is beyond. `abstract_convoy_bombs()` also counted a division standing in the hexrow itself.
* The key of chart 15.53 makes a battalion that commits under half of its maximum strength a shell, which may lower the size of the brigade or division it is attached to. The size of a group in close assault counted a formation by how many of its battalions fought, whatever they committed; it now uses the shell rules of 9.26 and 9.27, so that a brigade whose battalions commit under half fights as a battalion.
* Key f of chart 20.3: the South African road construction battalion and the two New Zealand railroad construction units take no replacement points, and an eliminated one comes back with the Commonwealth reinforcements of the sixth operations stage after. `arrive()` now brings it back; before, it stayed out of play.
* New open point F216: the keys of charts 4.46 to 4.49 stop a rating in parentheses only while a unit in the hex has ammunition and the rating without parentheses, where the erratum to 3.4 and 15.17 name no ammunition. The errata stand (reading A); under reading B a unit without ammunition no longer stops the rating in anti-armor fire and close assault.
* Chart notes read on the scan and added to the data: 6.3, 15.53, 19.5 (what counts as tank and as infantry), 20.3, 24.17 (road work), 24.18, 37.42, 40.8, 42.27, 45.5, 54.2 (the printed words and example on light trucks off a road), 54.5, and the keys of the aircraft and unit characteristics charts.
* Ruling F117 (30.41) is read by `plan_chariot_raid()` and the simulated player: under A, the default, "from July 1941" binds the attempt and the raid is planned up to seven stages before; under B no raid is planned before July 1941.
* `close_assault()` lets defenders without ammunition surrender only when they are assaulted (15.15): the check that the attacker commits close assault points (15.21, 15.29) now comes first. Before, units with no close assault points, such as a mine-clearing tank alone, made a whole hex surrender.
* Open point F152 (chart 54.2, note) is a choice the functions read: a track is not off-road for the extra breakdown point of light trucks (A, played until a ruling is set) or only a road is a road (B). `step_cost()` and the points kept apart for the light trucks of other units follow it; with the same seed the first stage of "Graziani's Offensive" gives 8 such points under A and 22 under B.
* Three open points that the print does not settle and that the functions decided silently are now choices the functions read; `rule_points$played_as` names the reading played until a ruling is set, and the points keep having no default. F154 (50.0): under B a TOE point carries one fire of each kind instead of one of its costliest kind (the same seed takes 434 instead of 286 ammunition points as own loads in the first stage of "Graziani's Offensive"). F155 (20.43, 17.35): under B gun replacement points need an instruction battalion in the hex. F147 (30.42, 30.45): under B a raid on Alexandria that was planned and not made in its seventh stage may be planned again.
* A replacement limit per two weeks (footnotes of charts 20.66 and 20.78C) runs over the first and second weeks of a month and over the third and fourth. `plan_replacements()` counted the current and the previous game-turn instead, so that points planned in the second week blocked the third. Found in the review of the Vassal module's charts and read on the scan of both charts.
* Three rules the package did not hold, found by testing every rule case that had no test under its number, each read on
  the printed page. Units with a parenthesized close assault rating that take part take at most a quarter of the losses, by
  raw points, and only if their owner names them (15.17). The Axis lays no new railway (54.42). `assign_scramble()` keeps
  fighters back for a scramble: they fly nothing else in the stage, and in a strict game only they may scramble (40.31,
  40.32); `simulate_game()` plays it, and a squadron scrambles to one hex (40.34).
* Four faults found by reading each untested case against the code: nobody builds on Malta before the date of the scenario
  (61.34, 60.46); in an assault from two hexes a unit alone in one of them uses its rating in parentheses (15.17); The Last
  Chance gives the Commonwealth ten supply dumps, five at most at the front and one at each of three named hexes, and not
  fifteen (63.35); `intercept_mission()` meets planes on a transfer in the segment in which they fly (42.12).
* Air facilities placed at set-up get the supply unit of 62.63 also without the logistics rules. The simulated player tops up a dump
  once instead of without end, and gives the air facilities their supply unit before the roads fill them (61.73).
* Faults found when a second reader broke the behaviour behind each new test: a squadron scrambles only from a facility that
  can still handle it (37.24); planes are not sent against coastal shipping or a kind of target the charts do not list
  (41.34, 41.12, 40.52); regular missions over a hex are resolved before the night ones (41.44); with abstract supply
  `reconnoitre_lane()` tells the cargo of a convoy it finds and not a tonnage (47.63); Operation Crusader gives the
  Commonwealth two landing strips to place in the Giarabub oasis, read as C1014 and the two oases of that name on sheet C
  (62.33); The Last Chance without logistics no longer sets up the thirteen front line supply units twice, asks for one at
  each named hex and keeps the two in the rear more than two hexes from the front (63.82); `place_setup_dump()` adds
  supplies to a dump of the same pool without counting a second dump.
* Every rule case has a test that names it or a row in `tests/testthat/untested_cases.csv` with the reason: a description,
  a heading, a matter of counters and records, a chart, or another case whose test holds the same rule, wholly or partly.
* Three things printed on sheet A and on chart 54.12 were missing; all were found by comparing the package with the Vassal module of the game and then read on the scan of the print. Malta has four airfields, each of level 6, and two places for flying boats: Safi, the flying boat basin of Kalafrana (3) and the alighting area of Valetta (1) are now set up beside Luqa, Takali and Hal Far (44.11, 44.12), so that a scenario that starts with Malta at full capacity has 24 airfield levels and not 18. The four off-map boxes carry printed anti-aircraft points, Tunis 15, Gabes 10, Tripoli 26 and Tripolitania 10: `scenario_game()` now sets them and `fire_flak()` adds them to the guns in the box (8.87, 46.21). The first row of chart 54.12 stands for each of the four boxes and not for Tunis and Tripoli only; `dump_capacity()` already treated every box alike, the row is renamed and the note on drawing water is added.
* Versions of the game: `versions()` lists `spi-1979` (the print with its errata), `vassal-2.1.0` (the Vassal module with its rulebook edition of July 2021) and `valefisk-video`, each with the number of readings in which it departs from the print and how many of them a function plays. `game_new()`, `scenario_game()` and `simulate_game()` take `version`; the game starts with the version's readings as rulings and `settings$version` records it. New tables `rule_versions` and `version_readings`.
* Ruling F130 (11.32) is now a choice the functions read: under B, which the edition of 2021 holds, `actual_points()` multiplies raw points by ten. `anti_armor_fire()` converts through `actual_points()`. Default A is unchanged; the same seed gives 1 damage under the print and 25 under `vassal-2.1.0` in the first anti-armor fire of "Graziani's Offensive".
* `ruling()` looks its default up in a table kept for the session instead of filtering the open points on each call.
* Every reading of an open point has a standing and its holders: `rule_points`, `rule_readings`, `rule_sources` and
  `rule_holders`, also as text files in the folder `variants` of the installed package. `rulings()` shows `standing`, `held_by`
  and `label` for each choice, so that a reading from another source is never taken for the print's. Only the print, its
  errata and, where they settle nothing, the package itself give a default; `test-n-variants-base.R` fails otherwise. The
  `settings` of `simulate_game()` count the standings of the rules a game was played by.
  `effect` tells whether any function reads a point: 53 of the 114 points are read by none, so that another choice there
  changes nothing in a game. `rulings()` labels such a choice "not played" and `rules_hash` leaves those points out.
* New `fill_log_sheets()` fills in the printed log sheets (4.52 to 4.55) from a running game, as 17 linked tables with a row
  per counter, box, truck load, convoy, plane, dump and so on, and not as pages. With `earlier` it redoes only the tables whose
  part of the game has changed. `log_sheet_fields$filled_in` names the table and column of each printed field, and five
  entries of `held_in` are corrected.
* `march_prisoners()` records the capability points the prisoners spend in the stage, which the prisoner log asks for (4.53).
* A function that takes a game plays by the rulings the game records and by no others. Rulings set for the session with
  `options(sandfront.rulings = )` reached every game that had none of its own, so a game recorded without rulings could be
  played by another reading. `scenario_game()` and `simulate_game()` take `rulings`; `simulate_game()` stops when rulings are
  in force that no game records, and its `settings` hold the choice at every open point (`rulings`) and a hash of them
  (`rules_hash`).
* Six hexsides had no height and carry one on the printed sheets: slopes between B3901 and B3902 and on the west side of
  B1201, B1401, B1601 and B2201 (join of sheets A and B), and a ridge between C4515 and C4615 (8.3). On the join sheet B
  draws the slope and sheet A, where these hexes are unnumbered part hexes, does not: sheet B is followed. The earlier
  settlement took sheet A's heights as a group. The redrawn map of the Vassal module has all six.
* Four hexsides are ridges and were stored as slopes: C4406 and C4506 by El Adem, C4515 and C4516 and C4610 and C4611
  between Tobruk and Gambut, D2827 and D2928 (8.3, printed sheets C and D). The earlier settlement had only asked whether a
  height stood there. The redrawn map of the Vassal module has the same four ridges.
* The player of `simulate_game()` places every pool of a set-up (59.41, 61.42, 61.6). It took the first pool only and stopped
  when that one had no place, so the Axis had no airfield, landing strip or ground support unit in the whole Short campaign
  and in The Race for Tobruk, and the Commonwealth lacked strips, fortifications and about 360 truck points. It also lays the
  dummy minefields (63.76, 63.77). The trucks allowed near Tobruk in Operation Crusader are a limit and were set up as a pool
  of their own beside it (62.34).
* `place_setup_work()` accepts the minefields that The Last Chance lists by hex number whatever their terrain (63.77). Three of
  the fourteen Axis hexes are rough and were refused, since the construction chart does not allow a new minefield there
  (ruling F37). The test of the ground is for the extra minefields the player chooses a hex for.
* The player of `simulate_game()` repairs vehicles in the Tripoli box and no longer tows them out of it with a recovery
  squadron (22.31, 22.65), which stopped the Full campaign at game-turn 38.
* `place_setup_dump()` gives the Axis ten dumps in all at El Alamein, seven real and three dummies, with at most five on map D
  and none over a third of its supplies (63.45, ruling F215). The pools for map D and for maps A to C had no limit together,
  so twelve dumps and six dummies could be placed.
* `intercept_mission()` meets the escort of the mission first, with the larger side as the attacker, and then attacks the
  screened planes with the fighters in excess (45.16, 45.18, 45.32). It stopped when the escort outnumbered the patrol.
* `tow_vehicles()` takes `path = "Tripoli"`: the Axis tows vehicles from hex A2802 to the major repair facility in the Tripoli
  box in six stages (8.84, 8.89, 22.31, ruling F214). Vehicles are towed once in a repair phase (21.63).
* Four independent checkers read 300 findings of the chapter by chapter check again. The faults they found in the package:
    * Prisoners without a guard are gone at the end of the stage (28.17, 28.23), and detaching a unit from the formation it is
      assigned to stops neither of them (19.43, 19.44).
    * The side that is not phasing blows up a dump only when it retreats (54.14).
    * Replacements are planned in the arrival phase when air or logistics are played, otherwise in the convoy schedule phase (20.63, ruling F129).
    * `fly_mission()` needs `aim` for a bombing or strafing mission in a strict game (41.12). An offensive patrol attacks the
      planes that fly into its zone (40.26). Both sides set squadrons aside before the Axis rolls for Malta (33.0).
    * `air_battle()` and `fight_planes()` take `replies`, the attacker that a defending plane fires at (45.24). An abort no
      longer multiplies the armed planes (38.43).
    * `strafe()` takes `configuration`: only configuration 2 of the Hurricane Mk. IID strafes armor (4.44, 40.54).
    * Flak short of ammunition fires the points it can pay for (50.2). Planes that crash land wait a stage, and the pilot of a
      lost plane dies or comes back (37.23).
* A stack that does not fit where it is driven splits: each formation retreats where it finds room, and what finds none
  stands and takes the extra losses (9.35). In a strict game an attached unit moves only with its parent or after
  `detach_unit()`, and a headquarters counts only the units in its own hex as attached (19.12, 19.43). A raider without
  stacking points no longer ends the allowance of a stack that the set-up puts over the limit (9.31), which stopped
  `simulate_game("The Last Chance")`.
* A second reading of every note and sentence that had only been marked as read, each run against the code, gave these corrections:
    * Headquarters. One without combat units attached attacks nothing (3.33), takes no stacking room (3.33) and is captured with
      its non-combat units (3.36, 10.29). The tanks of a headquarters fight only without combat units attached (3.35).
    * Stacking. Units that fall back keep to the limit where they stop (9.35), and a formation does not pass a full road hex in
      parts (9.34).
    * Breakdown. Vehicles that retreated from an assault are checked where they stop (8.12, 21.24). `tow_vehicles()` tows part of
      the vehicles in a hex with `toe` (21.63).
    * Movement. A mixed column with light trucks stays out of the desert, and nothing motorized assaults out of a salt marsh (8.37).
      `assault_barred()` has the argument `leaving`.
    * Naval fire. `bombard_from_sea()` shells a supply dump, port or air facility with `facility` (12.55), and the San Giorgio fires
      its flak for the Axis (30.17).
    * Replacements. Replacement points do not keep parenthesized ratings from firing (14.15), Scorpions stay with their unit
      (23.15), recce units take recce models and light tanks only (19.65), and commandos take points that trained with them (27.76, 27.89).
    * Raids. Planes on a flying boat basin are safe (27.54), a raid on a dump costs no trucks (27.55), and the cost of a landing
      comes from the length of the voyage (27.73, 27.83).
    * Units. Units of the sheet "Assigned Units without a Parent Formation" are assigned to nobody else (19.27), only German combat
      units give the Axis the higher initiative rating (7.2), the 20th Australian Brigade arrives with morale 0, the battalions of
      Trieste and Trento count as historically motorized (32.54), and the guns of coastal defences may move once their artillery is gone (4.48).
    * Supply. Blocking a port takes water in hot weather and no enemy zone of control (24.17), and `reconnoitre_lane()` answers one
      size of convoy, which the Axis may choose with `answer` (42.53).
    * Scenarios. Operation Crusader starts with the broken down tanks in Alexandria (62.32). Air facilities start with their supplies
      (62.35, 62.45, 63.45), trucks go to the formation that the reinforcement track names (4.43), and the German units of game-turns 21
      to 26 have their trucks at the start (61.43).
* A supply unit is a supply dump on the map (32.12): desert raiders raid it (27.55) and planes bomb and strafe it (41.35), and
  it goes when its ammunition and fuel are gone (32.15). Before, only supply units of a set-up without a name were hurt.
* `setup_notation()` returns its lists without names also with stringr 1.6 and newer.
* A site or building project whose last stage of work is done is finished at the start of the next construction segment
  (24.11). Before, it was finished at the end of the stage. Clearing a minefield still ends with the stage (23.22, 24.38).
* Infantry without water, and Italian battalions without water for their pasta, may not choose to pass their allowance
  (52.52, 52.6), but they do so in a retreat they are forced into (10.36). Before, `fall_back()` refused that retreat.
* A dummy dump or dummy supply unit that is bombed or strafed is revealed and removed, whatever the roll (54.12, 32.18).
* Commandos and raiders go aboard a warship in port before they can land from it, and they are lost with the ship when it
  is sunk (27.72, 27.83, 30.36, flag F213). `sail()` has a new argument `commandos`; a unit aboard does not move on land.
* `replacement_limits()` and `absorb_replacements()` keep to the weapons and maximum strengths printed in a unit's line on
  its sheet (4.46): infantry units no longer take guns, and a headquarters takes infantry points only.
* Only weapons marked as airdroppable go with an airdrop (42.41).
* A captured headquarters without combat values counts as one prisoner point (3.36). Before, it counted for none.
* `victory()` for the race for Tobruk (61.8) counts villages and major cities in Egypt only, not the oasis of Siwa, Bir
  Scheferzen or places without a printed village.
* The map (`map_hexes`, `map_sides`, `map_routes`) was compared hex by hex with a second, separate reading, and all 937
  differences were settled on the printed sheets. `coastal` is now measured on the sheets: a hex with printed sea on it,
  or a port. New side feature `"sea"`: the hexside between two coast hexes that lies wholly in the sea; no unit and no
  zone of control crosses it (8.32, 10.21). `tests/testthat/settled-map.csv` holds every settled place.
* Coastal ships sail through coast hexes as well as sea hexes (30.14). Before, no ship could reach Mersa Matruh.
* `simulate_game()`: a ground support unit that reacts alone (35.12) looks only at enemy units on the map. A game stopped
  when the other side had units in a box off the map.
* A forced retreat goes toward the nearest dump or city also when the side holds a dump in a box off the map (15.82).
* `rail_move()` sets no units down in a hex over the stacking limit (8.77, 9.31).
* Notes under the unit sheets, charts and scenario lists that no numbered case repeats, and that were stored as text
  without any function that followed them:
    * New `begin_refit()` and `finish_refit()`: the 102nd Anti-tank Regiment takes Deacons and one Royal Horse Artillery
      regiment takes Bishops in Cairo. The 11th Royal Horse Artillery of game-turn 92 is that refitted regiment; it
      arrived as an extra unit.
    * The Mersa Matruh garrison holds six units, stays in place, becomes the Selby Force in game-turn 12 and is disbanded
      in game-turn 21. The 1st Armored Brigade trains until game-turn 72. The Central India Horse is infantry until it is
      trained. ArKo 104, the Afrika regiments, the 15th Schützen Brigade, the 1st Free French Brigade, the 7th Blackshirt
      Legion and the Maletti Group have the limits of their sheets.
    * Chart 19.5: two companies attach free, three count as a battalion, and machine gun and heavy weapons units are not
      infantry for the limits.
    * Coastal guns take no artillery points, one anti-air point in a stage, and are not lost to an assault.
    * Chart 20.66: French guns are called up in Tunis, without a convoy. Chart 20.78: the infantry points of a game-turn
      all go to one city. Chart 54.5: attached trucks beyond the strength points of the parent take room.
    * 60.31: two Autoblinda 40 points start in Tobruk. 61.36: ten Italian prisoner points start under guard at Benghazi.
      Chart 30.6: `place_setup_ship()` lets a cruiser and two destroyers start at Valletta.
    * 61.41: `absorb_replacements()` rebuilds the six infantry battalions of the Sabratha Division, which start outside the
      game. Chart 4.43a: `return_formations()` and `arrive()` bring units back at full strength with the weapons they left
      with, or with those named in the new argument `refit`; the 42nd and 44th Royal Tank Regiment return with Scorpions.
    * Of the coastal guns of the 2nd, 4th and 5th Tobruk group four, two and two points fire at land targets. The desert
      patrols move and break down as units in medium trucks. The Ramcke battalions are infantry as targets.
    * The 22nd Guards Brigade attached to an armored division is assigned as a motor brigade group and may follow the
      organization of that game-turn. The artillery regiments of the brigades of the 10th Indian Division count against
      the three artillery units of the division (`assign_unit()`, `free_slots()`).
    * Addendum to 19.62: an eliminated unit of at most two strength points may be rebuilt (open point F45), and is
      independent if its place has been taken.
* 17.56: the dice of a surrender count for all points of the hex together, rounded down once. 28.18: trucks that carry
  prisoners need room for the guards as well.
* 24.79: a hex holds one flying boat facility and one other facility. A landing strip can become an airfield, and an
  alighting area a basin, and is out of use meanwhile.
* 24.12: the builders of a project take no room on the road. 54.12: no dump is built in an In Transit box.
* 21.14: every Commonwealth recce point has the breakdown adjustment of an armored car.
* 62.8, 64.73: `victory_points()` asks the supplies of the unit that holds a place, not of all units there (all of them
  only at El Alamein, 63.92). Under 62.8 the water is for a month, and guns count at the rate of their class.
* `move_unit()` refuses to stop a stack in an enemy zone of control when the stack alone is over the stacking limit of the
  hex (9.31, 10.23).
* Seven errata of 1979 that were stored and not followed: tanks, armoured cars, reconnaissance units and infantry in armoured
  vehicles do not attack without fuel (49.4); strengths in parentheses count in attack only when no unit in the hex has the
  strength without them (3.4), and save a lone headquarters from capture (3.36); a unit that was barraged still goes by sea
  (30.55), and troops and supplies share the room of a port (30.57); engineers may enter a hex in an enemy zone of control
  that a friendly unit occupies (23.11); the escarpment D2228/D2328 is on the map.
* A temporary repair facility in a major city that lost levels to bombs adds to the repair die like a major one (22.34).
* `sail_coastal()` and `ship_supply_unit()` measure the way themselves; the argument `sea_hexes` is gone. A ship moves four
  boxes in a stage (erratum 56.31), stays at sea when its points run out and goes on or turns back in the next stage.
* In the El Alamein set-ups the Commonwealth places two airfields on map E, not one, and Dekheila has one ground support
  unit, not two (erratum 63.3). Wadi Natrun is a landing strip (63.33).
* Motorized units use fuel in, to and from the Tripoli and Tunisia boxes (8.83): `off_map_move()` takes the fuel of the
  whole way from the dump of the box, which holds only what was brought there (8.88). It charged fuel only at A2802.
* The Kradschützen, the Bersaglieri machine gun battalions with the motorcycle symbol and the Bersaglieri reconnaissance
  companies ride motorcycles: they use no fuel (3.4, 49.12) and never enter desert (3.4, 8.45), alone or in a formation.
  They moved and drank fuel like trucks.
* `withdraw_formations()` takes `substitutes`: a similar unit at 75% goes in place of one below it (20.85). Which one comes
  back is open point F211.
* A ground support unit alone in a hex may react when an enemy combat unit comes beside it, and is lost only if it does
  not get away (35.12). It was lost at once. 8.53a reads otherwise; the choice is open point F210.
* Ground support units have the capability points printed on their counters: Italian 20, German and Commonwealth 25,
  American 30 (35.12). All had 30.
* `draw_first()` says whether a unit uses what it carries or the dumps in its hex first, for fuel (49.16) and ammunition
  (50.15).
* Where the Axis replacement pool gives an item two numbers, the total is their sum (20.61, 20.66). `replacement_limits()`,
  `plan_replacements()` and the unused points of `victory()` (64.74) counted only the last number, 169 points too few.
* In the Short campaign half of the early Italian points, rounded up, are gone (64.53); `short_campaign_pool()` rounded up
  the half that remains.
* Ground support units arrive in a Tripoli or Tunisia box or at Alexandria or Cairo, in the naval convoy arrival phase
  (34.82), and drive to their planes in the truck convoy phase (35.12). `add_sgsu()` put them at any airfield at once, and
  gave planes that the Axis had captured a Commonwealth unit; captured planes now count for the nation whose unit has them.
* Anti-armor fire is simultaneous: `fire_anti_armor()` notes the losses, and the new `resolve_anti_armor()` takes them off
  when all fire is done (14.0). `close_assault()`, `assault_hex()`, `end_combat()` and `advance()` call it.
* Units in reserve neither barrage, fire anti-armor nor assault (18.0), and a unit in Reserve II neither reacts nor
  retreats before assault (18.22).
* A close assault goes against three hexes at most, which must adjoin (15.24), and the points a unit used elsewhere count
  for the half of 15.25: `close_assault(elsewhere = )`. The defenders are out of it only when all are pinned (15.29).
* The captured percentage is rounded up once for the losses of a side, guns included (15.85, 15.86).
* `check_breakdowns()` takes all units that stopped in a hex and rolls once for each type, rating and column (21.28, 21.36).
* Truck points lost past those of the target come off its parent unit (12.46).
* `barrage_targets()` lists a dummy tank formation as an armored unit, and it can be shelled (12.22, 16.4).
* The capability points of an assault, and the cohesion they cost, count for the morale of that assault (6.22). They were
  counted only at the end of the segment.
* The organization size of 15.53 is that of the units that commit points, not of all that stand in the hex.
* A unit at cohesion -26 or worse fires neither barrage nor anti-armor (6.26).
* Units hit by anti-armor fire pay the points of an assault (11.27).
* `repeat_movement()` marks the segment as a repeated one, so 8.23 holds for units that did not move in the first.
* Each type of vehicle has one die in a repair phase (22.25, 22.34): a second `repair_vehicles()` or `repair_hex()` for it is
  refused. `repair_vehicles(place = )` needs a facility of that kind in the hex (22.31).
* The repair facilities of the scenarios work (60.33, 61.36, 62.5, 63.45). They were stored under a name that no repair rule
  read, so only facilities built in play repaired anything, and Benghazi was no major facility in Crusader.
* `send_patrol()` counts the light tanks of a mixed unit or headquarters and takes the losses of the patrol from them
  (16.11, 16.12). It read the first model of the unit only.
* Desert raiders. `raid_hex()` and `raid_on_rommel()` made from the next hex pay for entering the hex, and the raider may be
  spotted there before the raid, where the enemy controls the hex (27.41, 27.42, 27.62). So does an interception. A raid is
  made in the movement segment of the raider's side (27.52). The same raider meets a convoy once in a stage, wherever the
  convoy is (27.57).
* A raider that an enemy in its hex failed to spot may leave by `react()` (27.36); the package only wrote so in the log. An
  eliminated raider comes back four game-turns and a stage later, as the example in 27.16 has it. Rommel is raided once in a
  stage in the same hex (27.91), and once in The Italian Campaign, which is a shorter scenario (27.64). A raid never destroys an
  airfield (24.18) and needs an enemy one, or an enemy pipeline (27.52, 27.53). `raid_hex()` and `strafe_target()` cut the
  pipeline they hit; the water ran on before (52.25). A cut in the railroad, or an enemy on it, stops the water beyond it, and
  the Axis draws water by rail from Tobruk in the El Alamein scenarios (52.22, 63.73).
* Layforce waits a full game-turn of three stages in Alexandria before each landing, also when it has just arrived or come back
  (27.73), and six whole stages lie between two raids of the SAS (27.87).
* A raider may travel before it draws its weekly fuel, so that up to five stages pass between two draws, as the example in
  27.35 has it. Only one that ended a game-turn without a draw waits. It could not move in a new game-turn until it had drawn.
* A raid on planes takes a tenth of all planes in the hex, the type named in `raid_hex(plane = )` first (27.54), and the SAS
  its share of each type (27.86). Both counted each squadron on its own and rounded up every time. Planes in the air are
  spared.
* Patrols, second round. Only the phasing side sends one, with whole points and no unit named twice (16.12). An infantry
  point lost on patrol takes the truck that carried it (16.33). `patrol_report()` measures against the strength the
  units had when the patrol came (16.51). A hex counts as barraged by its mark, not by a name found in the log (16.21).
* A headquarters that loses its last tank or armored car stays in play as a non-combat headquarters, as one that loses its
  last gun does (3.34, 3.35).
* `place_dummy_tanks()` is refused where an Italian combat unit or headquarters stands (16.43).
* `leave_step()` lands the planes that are still out on strategic missions when the maintenance step ends (38.32).
* `send_patrol(victim = )`: the owner of the hex names the combat unit that takes the objective loss. Without combat
  units a truck point in the hex goes first (16.34).
* Units that enter the map at A2802 go on along the road when the hex has five units without stacking points (8.85, 9.25);
  only the five points were counted. The simulated player moves such units out of a hex with too many of them.
* The simulated player tries another unit when the one it picked cannot move, and in later segments picks among the units
  that 8.23 lets move. One unit without a way ended the movement of the whole segment.
* `game_invariants()` knows that commandos taken aboard wait in Alexandria (27.77). It reported them as units off the map.
* A unit pinned from the air fires neither barrage nor anti-armor (41.91, 41.92) and still defends when it is assaulted;
  it was left out of the defence.
* Fighters on offensive patrol attack at the end of the air combat step when nobody gave the order (40.26, 45.14).
* Only planes with the cannon strafe armor, and only infantry-type units are strafed as infantry (40.54, 40.65). Flak
  destruction takes only points with an anti-air rating (41.33). A combined mission has one target (34.34, 39.2).
  Strafing, flak suppression, transports and transfers are flown by day (39.42, chart 39.5).
* Fortifications shift the bombing column (25.23, 1979 erratum to 41.31), and one lowered to level 0 still shelters
  infantry from strafing: `strafe(fortification = 0)`, `NULL` for open ground. A dump hit costs a truck point for each
  tenth or part of one (1979 erratum to 41.35).
* Flak without ammunition is silent, each attack spends its own, and the planes struck are drawn at random (46.0, 46.14).
* `ready_planes()` tries a plane once in a maintenance segment (38.34) and serves every type of a mixed squadron (35.21);
  `fly_mission()` and `scramble_planes()` take `plane`. A scramble uses the line of the chart that scrambles (4.44).
* `reassign_planes()` keeps to the capacity of the squadron (35.23). A pilot who moves leaves his old squadron, and one
  pilot is rated 6 (40.13, 40.15). A squadron without a plane left still rolls for recovery (45.63, 45.66).
* Planes land only at a facility that stands and that no enemy holds (36.15, 37.23, 42.11). The way to a land feature is
  measured on the map (42.44), and supplies are dropped on clear, gravel or desert hexes only (42.43, 42.46).
* No air mission is flown under an enemy patrol that was not fought or did not leave (40.26, 45.14). The new
  `decline_air_combat()` sends all planes over a hex home when neither side wants to fight (45.14).
* The fighters over a hex fight one first wave, and the screened planes are attacked only after it (45.18, 45.24).
* The same planes reconnoitre a hex once, and no bombing is ordered over a hex that is reconnoitred (42.23, 42.25); dummy
  tanks are reported as three points, and `reconnoitre_hex(misstated = )` lets the owner be two points off (42.24).
* `scramble_planes()` leaves out the reserve (35.26), captured planes before their game-turn (35.27) and squadrons on
  strategic missions (39.16). A second emergency flight is refused (37.35), and planes in major cities are not disturbed
  by enemy units next to them (1979 erratum to 37.31 and 39.11).
* A squadron does not transfer to a facility that is full (36.12, 36.2). Planes on the ground are lost by a share of all
  of them, for the levels that were really destroyed (41.36). Transports carry one load, mines are laid once.
* The Axis plans points for the second and third game-turns before The Race for Tobruk (61.44); 60.47 does not hold in the
  full campaign.
* `plan_replacements()` and `roll_production()` plan before play what the scenario asks for: the Axis points of November
  1941 in Crusader (62.47) and the Commonwealth points of game-turns 105 and 106 in The Long Retreat (63.38). During play
  points are planned in the convoy schedule phase only (20.63).
* A ship is repaired in Valletta as in Alexandria (30.18), and its stages in port count from the first order on (30.37).
  A ship crippled at Valletta was stuck there for good.
* `raid_alexandria()` refuses negative damage and more than a ship can take (32.74), and reads the campaign game from the
  scenario (32.72). No ship sails after the harbour was attacked in the stage (30.43, 32.73).
* Without the air game the raid of the light flotilla is made at the end of the fleet phase (30.43); it could be planned
  and never made. Planes over the city hexes of Alexandria meet the ships in its harbour (30.32, 30.38).
* A warship comes back to Alexandria after its third stage in a row at sea (30.16); it stayed at sea and could go on
  firing. The stage of a trip between Valletta and Alexandria is no stage of repair (30.18, 30.37), and a ship worked on
  in the repair segment no longer sails in the same stage.
* The raid of the 10th Light Flotilla can be planned in Operation Crusader (62.37) and not at El Alamein (63.5). Damage
  in Alexandria harbour goes from ship to ship when the Axis names no spread (32.74); the rest was lost on a sunk ship.
* `return_unit()` brings back a battalion that `withdraw_unit()` took away by choice (20.9, 64.75). The return costs two
  victory points, which `victory()` now takes off, and the unit stays in play for 24 game-turns, six months.
* The dump at the end of a line of supply in the campaign must itself have an open way to Tobruk or to Nofilia, where the
  road to Tripoli leaves the map (64.71, 64.72). `supply_line()` takes the dumps that count.
* A fortification needs an infantry battalion of three points beside the engineers (24.42); two engineer battalions
  were accepted.
* The simulated player keeps a supply line: up to 12 truck convoys at a time go to the hexes in need (53.12, 54.16), ships and
  trains bring no more than the receiving dump takes (54.13), trains go to built dumps on the connected line (54.35), and
  engineers tear up railroad only near the enemy (24.66) and rebuild it where it is torn (24.63). Coastal ships carry
  ammunition and stores too (56.34), and a convoy counts the fuel it carries (49.18). Empty Axis convoys fetch
  supplies in Tripoli (8.84, 8.85, 8.88). One convoy a phase left the front without water, stores and ammunition.
* The simulated player repairs tanks only where the replacement points they become find room (22.11, 22.5, 9.31). A game
  stopped with repaired tanks in a full Alexandria, held by units that may not leave yet (61.38).
* A truck convoy takes the water of its own trucks from the water it carries (52.42, 52.45). It counted as without water
  (52.51) and could not move, whatever its load.
* The squadrons that the withdrawal schedule names, with 12 Beaufighters or with 12 bombers of 9 bomb points, have to be
  among those withdrawn (34.86), as long as the Commonwealth has one. A squadron with planes at other bases is no
  candidate (34.85); a game stopped when the simulated player chose one.
* The simulated player looks for another way when the road is full and the terrain beside it closed (9.33); units had
  no way out of Cairo over the Nile bridges.
* The simulated player moves surplus replacement points out of a full Cairo or Alexandria in the truck convoy phase
  (20.46), so that the units and points that land there next find room (9.14, 20.14, 20.76).
* A disbanded battle group leaves its trucks and their load behind as a convoy of its own (19.71, 53.11), and guards that
  go back bring theirs along (28.22). The load stayed with a unit out of play.
* Strengths printed with a scenario (61.32, 62.31, 62.32, 62.42, 63.31, 63.32, 63.41, 63.42) also hold for units the
  player places with `place_setup()`; only units with a printed hex had them. The 6th Royal Tank Regiment starts Rommel's
  arrival with its captured M 13/40 tanks, and the lists of II/5 Panzer, the Queen's Bays and the Nottingham Yeomanry
  are no longer skipped.
* Set-up entries: a headquarters printed alone starts alone, battalions start where they are listed also when their unit
  sheet belongs to a later headquarters, and the 2/15 Australian, the garrison of Soluch, the 4th Fanterie and the
  battalions of 2nd Artillery Raggruppamento are placed.
* The nine Italian tank battalions of the sheet "Unassigned Armored Units" are tank battalions. The sheet prints no ID
  code, so the package took them for headquarters without a movement allowance of their own.
* The II/155 Artillery Battalion starts with the guns of the I/75, whose place it takes.
* Headquarters that the unit sheets replace on a date get their new counter in the arrival phase: the 32nd Army Tank
  Brigade (51/1), the 21st Panzer Division (58/2) and the 7th Motor Brigade (68/2) take over place, state, units and
  stores of the 3rd Armored Brigade, the 5th Light Division and the 7th Support Group. Both stood on the map side by
  side before. With the 21st Panzer the 104th and 155th Regiments join the division and the II/155 replaces the I/75.
* The 2/1 Australian Pioneers have all capabilities of an engineer battalion, as their unit sheet says: they build, clear
  and lead others through minefields, work in ports and still fight as infantry. Before, only the organization limits knew it.
* The two thirds of 63.41 are taken of the maximum on the chart of unit characteristics, not of the strength on the
  unit sheet, and a heading of a unit sheet that is no unit is never set up.
* An engineer company clears its own way through a minefield but leads no other unit (26.24).
* Two tank delivery squadrons in one hex repair there (22.62); a game stopped when they did.
* Commonwealth planes may arrive in Cairo and Alexandria whatever the squadron capacity there (34.81); it limits
  arrivals on Malta and at the fields off the map only. A game stopped when all of them were full.
* A unit that comes onto the map from the west goes on along the road until a hex has room for it (8.85). It was put in
  hex A2802, over the limit, when ten road hexes were full.
* The simulated player moves a unit out of a full hex (9.14) also when it has fuel for the short way only or the roads
  around are full (9.33), and lets no unit absorb points that would fill its hex over the limit.
* `land_commandos()` refuses a coastal swamp hex, which no unit enters without a road or railroad (8.37); the cost was
  missing there. The SAS pays no terrain cost for a landing by sea (27.83), only Layforce does (27.73). A
  Commonwealth ship has to stand off the hex, and takes the SAS aboard in Alexandria (27.77, 27.83, 30.15). The SAS is dropped
  under the airdrop rules: open ground, no enemy zone of control, no storm, once in twelve stages (42.43 to 42.48).
* A dropped unit has used 5 points and may move and fight, but not choose to pass its allowance (42.47); it was charged
  nothing and could not assault. A unit flown in does not move, fight, react or retreat by choice (42.34).
* Checks of stacking and zones of control are faster; a stage of a campaign takes about a third less time.
* Commonwealth replacement points that fit in no single hex of Cairo or Alexandria are divided among the hexes of both
  cities (20.76), because points cannot march out in the movement segment (9.14, 20.46).
* The simulated player sends trained replacement points to units that need them in the truck convoy phase (20.44, 20.46)
  and moves points in training out of a full city hex to Helwan (17.32). They stayed where they landed.
* The delta is spared a sandstorm (29.41) everywhere: flights, refits, patrols, repairs and construction asked only for
  the map section. In a rainstorm a unit cannot leave the delta either (29.58).
* A sandstorm shifts the breakdown roll when at least half of the points of the *phase* were spent in it (29.45), not
  of the whole stage, and points spent in a retreat count.
* All Commonwealth airfields off the map have the weather of map E (29.1), not only Deversoir. No supply dump is built
  in a storm (29.42, 29.54), and a stage does not count for a road or railroad when the storm lies on the hex worked on
  (24.22), even if the crew stands beside it.
* Movement by road or railroad costs at least half a point a hex (8.31), infantry on foot pays nothing extra for a
  bridged major river, and a railroad through a swamp no longer cancels a minor river.
* `game_invariants()` counts tank points repaired in the repair phase against the stacking limit from the next movement
  segment on (9.14, 9.31), where it called the hex overfilled at once.
* The third battalion of a Bersaglieri regiment is a motorcycle battalion or another Bersaglieri infantry battalion,
  not a company (19.32), so the 10th Bersaglieri Regiment keeps its three battalions.
* The Ramcke battalions are heavy weapons parachute infantry and fill no place for an ordinary infantry battalion (19.33).
* Planes spend their TacAir only in air combat, strafing and flak suppression (38.43, 40.75, 50.2). A fighter that met
  nobody comes home armed, and a bomber that met no fighter pays only for its bombs. The two rows of chart 50.2 that say
  so are in `charts`.
* On the railway and between ports a truck point counts a tenth of a stacking point, a replacement point a fifth and a
  unit without stacking points a half (54.5). They went by rail without limit.
* `reinforcements` names the 1st, The Royal Dragoons, the 10th, QVOC Guides and the three tank delivery squadrons as
  single units (4.43).
* An instruction battalion needs a third of its strength to train other units, not half (17.35).
* The `rules` data give spring as the third week of March to the second week of June (29.1), as printed. They said
  the first week of June. `turn_season()` already used the right week, so no game changes.
* The `rules` data give the first upgrade of armored cars as stage 1 of game-turn 39 (20.55), which the package
  already played, instead of calling the date unreadable.
* Capability limits count per unit and for the whole stage. A Reserve I unit moves one hex in a segment, not
  one per order (18.22). Infantry on foot stops at one and a half times its own allowance whatever its parent
  is, and points spent in the enemy half do not use up that limit (8.17). Released Reserve II units have half
  their own allowance, 4 points for an allowance of 8, and points spent as the non-phasing side count against
  Reserve I (18.23, 18.24). Barrage, anti-armor fire and assault are refused to a unit that the points of the
  fight would take past its limit.
* Each vehicle unit burns fuel for the distance it moved itself, not for that of its parent. Motorcycles use
  none, and neither do headquarters whose strength is printed in parentheses (49.14).
* `designate_strategic()` sets squadrons aside for strategic missions before the Axis rolls for Malta (33.0, 41.0,
  39.16); a strict game asks for it. `malta_raid()` reads the scenario and the planes in Italy and Sicily from the
  game (44.23, 44.25, 44.41), bombers in Crete stay out of the raid (44.21), and a storm of the last operations
  stage no longer grounds the strategic missions of the next game-turn (29.0).
* `plan_convoy()` and `roll_convoy_tonnage()` work before play for the convoys a scenario starts with (60.37, 61.44;
  `turn`), take the tonnage of truck replacement points into account (56.24, 20.66), let the tonnage of a lane go to
  several operations stages (erratum 56.25), refuse negative cargo, and at shipping rate G send any tonnage to
  Tripoli (erratum to chart 55.3). Every booking of a bombed lane takes its losses (41.67), not only the first.
* Replacement points of a convoy land at the port of its lane and not always in Tripoli, five to a stacking point of
  the port, the rest in the next stage; each stacking point takes a tenth of the tonnage (chart 55.3, 20.45, erratum
  30.57). Troops the Commonwealth moves by sea cut the tonnage of their port as well.
* `set_half_rations()` looks at the need of all units in the hex (51.23). Stores and pasta water are issued before
  fuel and water evaporate (48.0), and a hot stage spares what units carry for their own use (29.34).
* `choose_player_a()` takes one of the two sides, once a stage (7.11, 7.16).
* Bombers and fighters fly to a convoy lane only after the search has located a convoy there, and all bombers
  of a lane attack together, once a game-turn (41.65, 41.66). `fly_mission()` took them before the search.
* Arrivals go to the places of 20.14 and 20.76 and count against stacking at the end of a movement segment
  (9.14, 9.31), so units over the limit in Cairo march out in the stage they land (20.12). Stacks that a set-up
  overfills stay until they move (59.2, ruling F160).
* A shell of a formation counts one level lower wherever size matters: stacking, zones of control and holding
  off (9.28, 10.11, 10.34). Holding off no longer counts headquarters twice.
* The San Giorgio also shells the land hexes next to it, lies in Tobruk at Rommel's arrival and is gone when
  Commonwealth engineers have cleared the harbour (30.17, 55.26, 61.6).
* `sail()`: ships reach Valletta only from Alexandria and return only there, the stage of the trip is neither
  port nor sea time and no second trip fits in it (30.18), a ship that fell below half its guns stays in port
  until it has more than half again (30.36) and the San Giorgio never moves (30.17).
* El Alamein: units change their guns before play without replacement points (63.31, 63.48;
  `upgrade_at_start()`, open point F208). In The Long Retreat Axis replacement points stay in Tripoli until a
  share is released, and the cut to 5% covers infantry and trucks too (63.47).
* `victory()` counts the replacement points left in the production charts of a campaign (64.74).
* `leave_vehicles()`: vehicles that leave the track in a salt marsh are abandoned, and the men and guns with
  them may be taken (8.44, 53.31). `recover_vehicles()` had nothing to recover in a played game before.
* `ready_planes(by_plane = TRUE)` refits plane by plane (38.39). Without the logistics rules only medium truck
  points arrive, and heavy ones with the air rules (32.52, 60.92, 60.93).
* `random_player()` closes the railway for a stage of the month and withdraws battalions in a campaign.
* The aircraft chart and the unit sheets hold the corrections of the 1979 errata (4.43 to 4.45): fuel of the
  Gladiator, range of the Cant Z. 506B, no bombs under the Bf. 109E, the
  1st Buffs and 1st Hampshire under the Matruh garrison, the French marines on the map from the start.
* The three tank delivery squadrons and the German recovery squadron arrive and stand in the set-ups (22.61,
  22.7, errata to 61.41 to 63.41). No game had them before.
* Planes that arrive when every field is full fill squadrons with room (34.81, 35.21) instead of stopping the game.
* Set-up of Operation Crusader: enemy trucks no longer count against the truck limit near Tobruk (62.34).
* `transport_planes()` finds the load of planes that carry it in their second configuration (42.31).
* `siphon_fuel(from = "vehicles")` (49.17, open point F209), `react_supply_unit()` (32.58), the SAS rides with the Long
  Range Desert Group in `move_raider(with = )` (27.88), Layforce arrives in Alexandria (20.14), ground support units
  beyond the printed counters need planes off the map (34.82), and abstract convoys lose replacements (32.65).
* `random_player()` carries out every order of `game_actions()` where the rules allow it, but `augment_anti_tank()`: it
  loads planes in every way the chart allows, forms guards and upgrades recce units for both sides, demolishes dumps
  and supply units, patrols lanes from the bases of 40.24, and leaves no hex over the stacking limit when it detaches units.
* Tests fail when a played game skips a step or an order, when a function that changes a game is played by
  nobody, and when two functions share a name.
* Rules that a function stated and no action applied are applied now. Movement: towing heads for the nearest
  repair facility and leaves hexes next to the enemy alone (21.64, 21.67), captured vehicles and prisoners
  make their free move once (21.55, 28.12), the cargo of trucks that stay behind stays with them (21.41),
  guns with a printed allowance of 0 count as 10 (6.11). Units: commandos live off their own supplies for
  three stages (27.74, 27.84) and take replacements by their own terms (27.76, 27.89), an eliminated engineer
  unit can be rebuilt (23.12). Combat: assaults and anti-armor fire remove dummy tanks (16.46), artillery does
  not harm an alighting area (36.4). Set-up: units can start with loaded supply units
  (`load_starting_points()`, 59.66), anti-aircraft units leave games without the air rules (32.8). Air:
  German bombers must keep their share in Crete (43.1), squadrons in the Mediterranean boxes refit without a
  limit (43.22), a squadron flies one sortie.
* The trucks of a headquarters carry the units of its formation that stand with it (8.95, 8.96). Only the
  trucks attached to a battalion itself counted before, so no division whose trucks were with its
  headquarters was ever motorized.
* Units with an asterisk after their allowance in the characteristics charts keep it, whatever weapons
  they have (4.46): most headquarters, 74 units in all.
* `fuel_load()`: a tank holds the fuel for the allowance of its own model, a truck what chart 54.2 says
  (49.14). The allowance of the slowest part of the formation was used for all of them.
* Men who ride in the trucks of the headquarters above them count as riding: halftrack infantry has its armor
  protection, and the trucks are lost with the men (12.46, 14.48, 40.61).
* `deliver_by_air()` goes by the unit sheets and the counters: the battalions of the Folgore division and of the
  Ramcke brigade may be dropped, the Libyan parachute regiment may not (42.41), and motorcycle units may
  be flown (42.37). It looked for words in the names of the units and got all of these wrong.
* `move_by_sea()`: several units share the one transfer of a port, up to the smaller of the two capacities
  (30.52, 30.54). A small port takes one unit without stacking points; a whole battalion could land before (55.3).
* `lay_mines()`: mines laid from the air close the port as the case says. They were logged and did nothing.
* `random_player()` gives twelve more orders, among them supplies for raiders, supply units by air, towing of
  captured vehicles, guards that go home and anti-tank batteries.
* Rommel is in play. He was listed under the sheet name of his counter, so none of the rules in 31.0
  ever applied. He arrives at 20/2 and starts with any German unit in Operation Crusader and the Alamein
  scenarios, whose set-ups do not name him (open point F200).
* Games without the logistics rules start with the supply units, dummy units and depots that the
  scenario lists, each with its own ammunition, fuel and motorization points (32.1, 47.3, 60.34, 60.44,
  61.72, 61.73, 62.62, 62.63, 63.82, 63.83; `place_setup_supply_unit()`). They were one stock in each hex
  before, and units moved and fought without paying for it. Trucks go first to the infantry that was
  motorized historically (32.54), and raiders need no water (32.11).
* 54.31: a railway run carries troops or supplies, not both. The check read a log line that no function
  wrote, so it never applied.
* 8.71 (errata), 54.41 to 54.46: the Axis moves units and supplies by rail over at least five connected
  rail hexes that its combat units went through last, in its truck convoy movement phase, and loses its
  rolling stock with them. The step in which it could do so was skipped before. Open points F206, F207.
* 24.9, 54.13: supplies unloaded in a hex without a dump no longer make one. The hex keeps the small
  limit of chart 54.12, and truck convoys do not load there.
* `load_supplies(unload = TRUE)` took the load from the fuel tanks of the convoy as well as from its cargo.
* 28.16: Axis prisoners leave the game through the Sirte box from A2802. 61.31: the LRDG unit at Jalo
  starts on the map. 61.38: the 18th Australian Brigade arrives in April 1941 in The Race for Tobruk
  (`arrival_dates()` has a new argument `scenario`).
* `random_player()` sends its convoys to the hexes that are short of supplies, one convoy to each, and
  `moves = Inf` plays every order it finds in a step.
* `simulate_game()` plays every step of the sequence of play, with the logistics and air rules
  (`logistics`, `air`, both `TRUE`). It played neither before, and moved, fired and assaulted only.
  A player gives the orders: `random_player()` or a function of your own (`player`). New `game_actions()`,
  `play_step()` and `setup_player()`; the result has `orders`, which counts what was tried, played and
  refused and by which case.
* Scenarios set up planes, pilots, Malta, the fleet and coastal ships (59.3, 59.54): `setup_planes()`,
  `place_setup_planes()`, `assign_setup_pilots()`, `place_setup_ship()`, `scenario_planes()`,
  `scenario_ships()`. Planes, ships, pilots and points arrive with `arrive()`, and squadrons that must
  leave are asked for (`withdrawals_due()`). Open point F201.
* 4.25, 59.2: units of a set-up start assigned and attached to the formation that the entry names, and
  brigades with a list of their own in brackets get that list. The hexes of Graziani's Offensive are no
  longer over the stacking limit. About 20 names that the set-up did not match are matched, among them
  the I(M), II(M), IX(L), LXII(L) and LXIII(L) tank battalions.
* 49.14 to 49.16: units carry fuel in their own tanks (`fuel_load()`, `fill_tanks()`). Open point F202.
* 53.11, 59.45: first line trucks can start loaded (`setup_load()`); loaded trucks carry fewer men.
* 19.46, 19.62: units attached to a headquarters that is lost go to the formation above it or stand
  alone. They stayed attached to the lost unit and could not move.
* 8.85: units that arrive from Tripolitania stop on the road hexes from A2802.
* `convoy_lanes_allowed()` works for every scenario and game-turn, `stage_events()` for a game made with
  `game_new()`, and `close_railway()` is exported.
* 15.82: hexes retreated count from the hex left and from the attackers, whichever is less. A retreat
  that slides around the enemy no longer counts in full.
* 54.17: modified rolls of -1 and 7 destroy 0% and 100%. Open point F77 is settled by the errata.
* 4.43: 42 RTR arrives at 28/2 with 4 medium trucks, not 4 Matildas, and 64/2 withdraws the 32nd Army
  Tank Brigade, which returns at 76/2.

* 19.21, 19.23: `assign_unit()` compares the kind of the unit with the free places of chart 19.3, not only
  the number of units. New `free_slots()`.
* 19.7: battle groups cost the points of attaching, may hold Italian units with a German one, follow the
  notes of the unit sheet and are disbanded by `detach_unit()`.
* 19.8, 19.9: new `augment_anti_tank()` gives anti-tank points to Axis infantry headquarters and
  Commonwealth infantry battalions. Before, only the checks existed.
* 14.6: a hexside shifts anti-armor fire only when all attackers cross one. Before, attackers in a hex
  without a marked hexside were left out of the test.
* 14.34: fire at assaulting armor is barred by the direction of the assault, not by that of the fire, and
  minefields shift the fire of the phasing player only (chart 8.37, note 13). New open point F204: the
  hexside does not shift the fire of the non-phasing player.
* 20.82, 64.75: `withdraw_unit()` tests the strength of a headquarters together with the units attached to
  it. It tested the headquarters alone, so a division of empty battalions could leave. A battalion below
  75% that leaves with its headquarters earns no points.
* 20.8, 20.76: formations that the schedule withdraws and returns do so. New `withdrawals_listed()`,
  `withdraw_formations()`, which `advance()` calls at the end of a stage, and `return_formations()`, which
  `arrive()` calls. New dataset `formation_moves`. Before, no function read these lines of the schedule.
* 4.46, 19.6: the maximum strength of a unit is that of its type. 110 units had their strength at the start
  as maximum and could not grow.
* 20.3, 20.77: `absorb_replacements()` charges what the chart asks for a strength point and takes gun points
  with `guns`. New `upgrade_infantry_unit()`. Before, only the price existed.
* 19.63: new `rebuild_headquarters()`. Before, only the check existed.
* 21.41: half of the breakdowns stay where a unit began to move near a large enemy unit.
* 50.12: units without ammunition do not enter an enemy zone of control, and surrender under anti-armor
  fire. 50.15: an assault goes ahead with the ammunition there is.
* 15.29, 15.82: each hex that a retreat falls short costs 10% of the strength.
* 32.17, 32.18: units without a supply unit surrender in games with abstract supply.
* 3.4: Italian emplaced guns never move, and only they fire at ships with full points. Guns with an allowance of
  0+ move with trucks and fire at ships at the reduced rate.
* 8.42, 21.23: vehicles of a formation on foot pay for terrain and collect breakdown points as vehicles.
  New open point F205: where the two costs differ, the formation pays the dearer.
* 8.53: the unit that reacts compares its allowance with that of the whole moving formation.
* 15.3: heavy weapons and machine gun units are known by the symbol of the counter, new column `symbol` in
  `order_of_battle`. The name found 33 of 54.
* 21.14: Commonwealth recce vehicles that are not armored cars have no breakdown adjustment. (Wrong, corrected above:
  they have the same one column to the left.)
* 32.65: the second division in the abstract game is the second westernmost complete one.
* 4.43: the truck points of the reinforcement tracks arrive, 2,076 for the Commonwealth, 885 for the Italians
  and 562 for the Germans. No function read them. The remarks of the schedule are in `reinforcements$note`.
* 20.14: the Tiger convoy arrives.
* 20.73: new `roll_production()` brings Commonwealth infantry and truck points into a game. Axis trucks are
  planned with `plan_replacements("trucks", ...)`. 58.43: a tenth of them supplies the air facilities without
  the air game.
* 20.66, 20.78: points that arrive have the ratings of their weapon. The charts write 45 items differently from
  the weapon tables, so they arrived as artillery without ratings.
* 63.38, 63.47, 64.53, 64.54: the scenarios limit what `plan_replacements()` may take from the pools.
* 59.36, 60.32, 60.37, 60.45, 60.47, 61.37, 61.38, 62.32, 62.37, 63.38, 63.5: actions that a scenario holds back
  are refused. Before, only the arrival of planes looked at `scenario_rules()`.
* 20.15: only what the rule allows goes to Benghazi. 21.61, 21.66: vehicles are not towed out of an enemy zone
  of control without a friendly unit, nor after a failed field repair. 36.4: alighting areas are not shelled.
* 22.13: recce vehicles known by the code of their unit can be repaired. It stopped the game.
* 51.17: stores for prisoners round down with open point F132.
* 3.22: a gun unit without strength is a gun target. Before, `barrage_targets()` stopped on it.
* New datasets `log_sheets` and `log_sheet_fields`: the 13 printed log sheet forms (4.5). `held_in` says
  where the game holds each field.

## State the log sheets record and the game did not

* Cargo follows its trucks. Trucks destroyed (12.46, 27.58, 40.62, 41.32), broken down (21.43, 21.45),
  towed, repaired, captured, surrendered (50.16, 51.16), split off (8.97), passed to a parent (8.96) or
  withdrawn take their load with them. Before, the load stayed with the unit whatever happened to the
  trucks. `split_trucks()` and `raid_hex()` gain `cargo`, and `raid_hex()` gains `convoy`.
* Open point F203: the trucks of an eliminated unit without a parent in its hex leave play.
* Trained infantry points ride on a truck convoy with `attach_unit()` (20.44). They take room from
  supplies, and raids on the convoy (27.58) find them; `raid_hex(replacements = )` is worked out.
* Replacement points due by sea sail in a lane and share its losses (41.67, 56.24):
  `plan_convoy(replacements = TRUE)`, columns `lane` and `lost` in `pool`. Before, they landed whatever
  happened to the convoy. Escapees that return need no shipping (28.24).
* `prisoners$nation` keeps the nation of prisoners, `vehicles$holder` the side that holds captured
  vehicles, and `planes$armed` is a number of planes, no longer yes or no for the squadron.
* A dummy dump added with `add_dump()` can be raided (27.56).
* `demolish_dump()` finds out by itself whether the dump was just captured and how far the enemy trucks
  are (54.17), and `victory()` counts the points for voluntary withdrawals (64.75).
* `game_invariants()` checks that cargo fits its trucks, that no supplies are held by a unit out of play
  and that no more planes are ready than a squadron has.
* `sentences$tested` marks the rulebook sentences that a test names. `disposition` `"cited"` only says
  that a function names the case.

## Documentation

* Help pages of the 74 order functions that refuse a unit out of play since the fix of 19.62 say so: 32 pages have a
  section "Units out of play". `?set_position` tells that a unit whose parent stands in another hex counts and is rated
  by itself. Found by listing every function changed since the last documentation run.
* `?stack_points` tells that units leaving a hex are weighed as they count in the next one (9.16, 9.35).
* The records of F113 and F114 hold what the replays after the fixes showed; both stay open.
* The sections "Open points" give the status of each point, so a page shows which readings are settled from the
  documentation and which are fills that await a ruling.
* `?setup_pools` tells of the supply unit of an air facility without logistics (62.63) and of the front line
  supply units of The Last Chance (63.82); found by following changed internal functions to their callers.
* Every open point that a function reads is named on a help page: 25 pages have a section "Open points" with the
  question, the reading played and the other readings, for the 42 that no page named.
* Help pages of functions that existed before and changed in PRs 89 to 139 follow the code again: whole planes
  only, the target of a strafe-and-bomb mission, night missions after regular ones, the plane flak takes (F150) on
  `?add_planes`; column `now` of `scenario_setup()`; the host of 62.41 and the labels of 63.82 (F75) on
  `?setup_pools`; no work in an enemy zone of control and no new Axis track on `?start_project` and
  `?begin_construction`; forward guns (F118) on `?set_position`; hunger by unit or hex (F122) on `?stores_use`;
  the return of construction units on `?surrender_units`; the scenario date of building on Malta and what a
  search learns with abstract supply on `?malta_raid`; the half-month limit on `?plan_convoy`.
* No example is in `\donttest{}` any more: every example of every help page runs in every check.
* `?sequence_of_play` runs `rommel_returns_to()` in its examples. `README.md` is knit again and `rule_coverage`
  rebuilt after PRs 126 to 139.
* `?history_script` runs `history_player()`, `reenactment_journal()` and `reenact_order()` in its examples; they had
  none. `README.md` is knit again and `rule_coverage` rebuilt after PRs 89 to 119.
* `README.Rmd` is the source of `README.md`; its examples are run when it is knit.
* New vignettes: `vignette("sandfront")` on the rulebook tables, rule functions and state actions, and
  `vignette("unclear-rules")` on open points, rulings and coverage.
* `_pkgdown.yml` groups the reference pages by subject.
* Every exported function is called in the examples of its help page (197 were not), and functions that
  share a page are named in its text with the case they carry out.
* `?rules` says what `status` in `rule_references` measures.
* `vignette("sandfront")` shows the log sheet tables. The slow scenario examples of `?holds` and
  `?motorization_points` are in `\donttest{}`, so no help page takes more than five seconds.
* The basis of open point F135 gives 8.77 with its limits: units board and leave anywhere on the line within the
  stacking, direction and no-CP limits. `rule_coverage` is rebuilt after the last merges.
* `dplyr::pick()` and `dplyr::everything()` are imported; `R CMD check` noted them as undefined in `assault_hex()`.
* `?move_unit` names the stacking limit for a stack that stops in an enemy zone of control (9.31).
* `?water_use` says where the water of the railway ends (52.22, 52.25, 63.73).
* `?send_patrol` follows the second round on patrols and dummy tanks (16.12, 16.33, 16.43, 16.51).
* The emergency flight in the examples of `?add_sgsu` lands at an air facility, which the flight now needs (42.11).
* `?plan_supply_units` says where `raid_alexandria()` takes `campaign` from.
* `?arrive` documents the argument `hex` of `return_unit()`.
* `?rail_move`, `?engineer_kind`, `?reduced_toe` and `?setup_pools` follow the changes to 8.85, the engineer
  capability of infantry, 63.41 and the strengths of units placed in the set-up.
* `?add_dump`, `?begin_construction` and `?weather_roll` say what a storm does to `build_dump()`,
  `progress_construction()` and the breakdown shift (24.22, 29.42, 29.45, 29.54).
* `jsonlite` and `withr`, which tests use, are in Suggests. The scenario example of `?reduced_toe` is in
  `\donttest{}`.
* A check with `--as-cran` is clean of documentation findings: `type` of `withdraw_squadron()` is on its
  own help page, `by_plane` of `ready_planes()` is documented, no example line is wider than 100
  characters, `codetools`, which a test uses, is in Suggests, and the map datasets that functions
  read are declared with `utils::globalVariables()`.
* `?map_hexes` has examples; `stranded_prisoners()` is listed with the other prisoner functions.

## Speed

* What follows from a game state (formation membership, capability point allowance, mover, formation
  size, zones of control) is worked out for the whole table at once. A stage of `simulate_game()` takes
  about a fifth to a third of the time; seeded games give the same result as 0.3.1. The game state,
  the exported functions and their arguments are unchanged.
* The logistics game, truck convoys, combat and air missions read the state's tables as plain vectors, and
  zones of control are kept per hex. With 230 to 400 units on the printed map the stores, water and
  ammunition of all units take 7 to 20 times less time, truck convoys 3 to 9 times, fights 2 to 6 times
  and air missions 1.4 to 4 times. The resulting game states are identical.
* `simulate_game()` sets up a game and plays its first two stages in about half the time. Places in the
  scenario texts, the front line, formations and the cost of each step on the map are kept once worked out.

# sandfront 0.3.1

Review against the play-through video "The 1,500 Hour Board Game" (603 claims, three council rounds),
merged onto 0.3.0. Details: `video-review/HANDOVER.md` beside the package files.

* State actions now enforce rules that existed only as data or pure functions: barrage and bombing pins
  in movement, reaction and retreat before assault (12.44, 41.91), the two-hex rule over movement
  segments (8.23), duty to attack (10.31 to 10.36), pasta and water limits (52.5, 52.6), forced retreat
  distance (15.82), pilot ratings per plane (40.11), Malta raids (44.2), convoy flak and reconnaissance
  (41.65, 42.54), ship recall after a bombardment (30.25), headquarters without guns (3.34), unit
  ammunition loads (50.0), turn-dependent weapon ratings.
* `advance()` runs the breakdown segment, the duty to attack, the first initiative, Rommel's recall
  (31.0), ground support upkeep (35.14), monthly truck losses, sandstorm refits and the end of a scenario.
* Open points F109 to F162 added; rows without a documentary answer have status `"ruling needed"` and
  no default. No default is taken from the video's house rules.
* Errata rows 59.2 and 11.32 completed; aircraft chart key 4.44 added.
* `arrive()` gains `pilot_rolls`; `fire_barrage()` gains `target_hex`; `fight_planes()` gains `count`;
  new `unmet_duty()`, `settle_duty()`, `recall_ships()`, `roll_convoy_tonnage()`.

# sandfront 0.3.0

## The printed map

* `map_routes`: roads, tracks and railroads are traced by eye, hex by hex. Finished
  and unfinished roads together are one connected network (0.2.0 had 66 pieces). Unfinished roads and
  railroads have `state = "unbuilt"`.
* `map_hexes`: terrain follows the printed terrain key and was corrected by eye;
  heavy vegetation and swamp are read. New columns `place` (village, bir,
  oasis), `printed_name`, `black_dot`, `doubt` and `coastal`; `region` is
  `"Libya"` or `"Egypt"` by the dotted line printed on sheet C.
* `map_sides`: major and minor rivers and lakes are told apart; sides that the
  colour reading had wrong are dropped or set.

## Simulated games

* The holder of the initiative may let the other side move first in a stage (`choose_player_a()`, 7.15); the simulated player now does so at
  times. It never did before.
* `simulate_game()` plays on `printed_map()` and places the units whose hex the
  scenario leaves to the player. `map = NULL` and `place_free = FALSE` give the
  0.2.0 behaviour.
* Reinforcements arrive (20.11), Axis units march from Tripoli to the map (8.84)
  and a campaign stops at once under 64.71 and 64.72. The result counts units
  `arrived` and combats `refused`; stacking is a checked invariant.
* `simulate_game()` takes `resume` and `file`, so a long campaign can be played in
  pieces with the same outcome as one run.
* `place_setup()` takes `parent`, for units that start attached.
* A stage takes about a quarter of the time it took in 0.2.0, or less.

## Victory

* 60.81: the Halfaya Pass is C3922. 61.8: villages printed in Egypt count. 62.8:
  a unit of any strength scores. 60.82, 64.72: `victory()` works out whether an
  Axis unit has a line of supply as far as the game holds it.

## Bug fixes

* `scenario_game()` opens the roads and railroad that a scenario finds built and
  cuts the railroad of 63.72; 62.5 has its pipeline.
* A bombed road is a track until rebuilt (24.52). A built road hex opens only
  the links to hexes that are built (24.53). A railhead can be destroyed
  (24.66). The Benghazi to Barce line is out of use everywhere (8.71).
* A road through swamp no longer has a missing cost in a rainstorm; new ruling
  F163.
* `legal_moves()` leaves out hexes barred by 8.15, 8.17, 8.19, 12.44 and 18.22.
* `place_setup()` refuses sea hexes and hexes with enemy units.
* `sail()` accepts all-sea hexes (30.15). `coastal` is every hex beside the sea.
* 64.71: with the logistics game the capitals need supply.
* 61.8: with nobody in Tobruk the Commonwealth wins.
* Capturing a dump without limit no longer stops the game.
* Movement costs kept between calls now follow the rulings F36 and F102 of the
  game that asks.

# sandfront 0.2.0

* `printed_map()` with `map_hexes`, `map_sides` and `map_routes`: the terrain,
  hexside features, roads, tracks and railroads of map sections A to E, read
  from the scans (`data-raw/maps.R`).
* `move_unit()` rolls for an enemy minefield on the path (26.15, 26.25) and
  takes `rolls`.
* Bombing a fortification outside a major city marks the hex for repair
  (41.37, 22.34); squadrons draw abstract supply when readied without the
  logistics game (47.23); barrage, anti-armor and assault draw abstract
  ammunition.
* `overstacked()` uses the same count as `stack_ok()`.
* `move_by_rail()` is `rail_move()` and works where road and railroad share a
  hexside.
* `simulate_game(stages = Inf, combat = TRUE)` plays a scenario to its last
  stage with random barrages and close assaults and returns `victory()`.
* The sequence now runs dummy minefield removal, barrage resolution, stage
  events, construction progress, minefield clearing, squadron checks, raider
  supply and scenario initiative.

# sandfront 0.1.0

* First version: land, air, logistics and abstract games, the scenarios of
  sections 59 to 64, a sentence-level registry of the rulebook and a coverage
  ledger.
