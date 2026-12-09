# Conclusions of the human inference engine

The human inference engine,
[`Mastermind.Inference.Human`](Mastermind/Inference/Human.hs), follows the
game the way a person would. This document lists every kind of conclusion
it draws, suggests a name for each kind, links to the function that draws
it, and shows a history in which the engine draws it.

## What the engine knows

The engine keeps three kinds of knowledge:

- **Colors.** A peg known to be in the code is *present*, a peg known not to
  be in it is *absent*, and any other peg is *unknown*. Two pegs are *tied*
  if the engine knows that they are both present or both absent. The engine
  tracks colors until it knows all colors of the code; from then on it only
  resolves positions ([`Phase`](Mastermind/Inference/Human.hs#L19-L27)).
- **The grid.** For every slot, the pegs that can still go there.
- **Clues.** A clue says that exactly *n* of some placements are correct,
  where a placement is one peg in one slot, such as 4 in slot 1. Every
  scored guess is a clue: as many of its placements are correct as it has
  pegs in place. The engine shrinks clues as it learns, and derives new
  ones ([`HitClue`](Mastermind/Inference/Human.hs#L290-L296)).

After every round, [`newRound`](Mastermind/Inference/Human.hs#L64-L74)
updates the colors. Then [`settle`](Mastermind/Inference/Human.hs#L84-L96)
alternates between inferring the grid
([`refinePositions`](Mastermind/Inference/Human.hs#L328-L357)) and learning
colors from the grid
([`learnFromGrid`](Mastermind/Inference/Human.hs#L98-L109)) until neither
changes. This way, conclusions build on each other: an absent color leaves
the grid, and a narrower grid can reveal more colors.

The engine also picks guesses
([`makeGuess`](Mastermind/Inference/Human.hs#L144-L153)). That draws no
conclusions and is not covered here.

## Reading the examples

- Slots are numbered from 1, left to right.
- A score such as `1/2` means one peg in the right slot and two pegs of the
  code in all. The game prints it as `1 / 2`.
- Grids appear as the game prints them, one group of pegs per slot:
  `0  16789  26789  36789  5` says that slot 1 holds 0, slot 2 holds one of
  1, 6, 7, 8 and 9, and so on.
- The examples use the default game, pegs 0 to 9 in five positions, unless
  they say otherwise. Each one names the secret so that the scores can be
  checked; the engine never sees it.

To replay an example, give the secret as *CODE* and the guesses on standard
input. The game prints the grid of the human engine after every guess:

    printf '01234\n12345\n' | mastermind 01865

In the source tree, replace `mastermind` with `cabal run -v0 mastermind --`.
The game does not print the colors the engine knows, but an absent color
disappears from the grid.

## Overview

| Conclusion | In short | Drawn by |
|---|---|---|
| [Swap gain and swap loss](#swap-gain-and-swap-loss) | Two guesses differ in one peg, and their color counts by one: the peg that adds the color is present, the other is absent. | [`learnColors`](Mastermind/Inference/Human.hs#L158-L172) |
| [Swap tie](#swap-tie) | Two guesses differ in one peg and have equal color counts: both pegs are present or both are absent. | [`learnColors`](Mastermind/Inference/Human.hs#L158-L172) |
| [Tie resolution](#tie-resolution) | One peg of a tie is known: the other has the same status. | [`propagateTie`](Mastermind/Inference/Human.hs#L208-L215) |
| [Spent count](#spent-count) | Present pegs supply the whole color count of a guess: its unknown pegs are absent. | [`learnFromCount`](Mastermind/Inference/Human.hs#L191-L200) |
| [Full count](#full-count) | A guess needs all of its unknown pegs: they are present. | [`learnFromCount`](Mastermind/Inference/Human.hs#L191-L200) |
| [Last colors](#last-colors) | Only as many pegs are not absent as there are positions: they are all present. | [`refineColors`](Mastermind/Inference/Human.hs#L174-L183) |
| [Full palette](#full-palette) | All colors of the code are known: every other peg is absent. | [`settle`](Mastermind/Inference/Human.hs#L84-L96) |
| [Unplaceable color](#unplaceable-color) | No slot allows a peg: it is absent. | [`learnFromGrid`](Mastermind/Inference/Human.hs#L98-L109) |
| [Indispensable color](#indispensable-color) | The slots cannot all be filled without a peg: it is present. | [`learnFromGrid`](Mastermind/Inference/Human.hs#L98-L109) |
| [Struck color](#struck-color) | An absent peg leaves every slot. | [`settle`](Mastermind/Inference/Human.hs#L84-L96) |
| [In place or absent](#in-place-or-absent) | A guess has no misplaced pegs: each of its pegs leaves every other slot. | [`refinePositions`](Mastermind/Inference/Human.hs#L331-L339) |
| [Residual clue](#residual-clue) | A clue drops ruled-out and confirmed placements, leaving an exact count over the rest. | [`reduceClue`](Mastermind/Inference/Human.hs#L298-L318) |
| [Spent clue](#spent-clue) | A clue has no hits left: its placements are ruled out. | [`clueDeductions`](Mastermind/Inference/Human.hs#L400-L408) |
| [Full clue](#full-clue) | A clue needs a hit from every placement it has left: all of them are confirmed. | [`clueDeductions`](Mastermind/Inference/Human.hs#L400-L408) |
| [Starved placement](#starved-placement) | A placement would leave a clue short of hits: it is ruled out. | [`leavesEnoughHits`](Mastermind/Inference/Human.hs#L380-L385) |
| [Split count](#split-count) | Two clues share placements and the bounds on the shared hits agree: exact counts for the shared part and for each clue's own. | [`compareClues`](Mastermind/Inference/Human.hs#L440-L466) |
| [Exclusive swap](#exclusive-swap) | Two clues with equal counts differ in two placements that exclude each other: neither is a hit. | [`compareClues`](Mastermind/Inference/Human.hs#L461-L466) |
| [Naked single](#naked-single) | A slot has one peg left: that peg leaves every other slot. | [`collectDeductions`](Mastermind/Inference/Human.hs#L359-L369) |
| [Hidden single](#hidden-single) | A present peg has one slot left: it goes there. | [`collectDeductions`](Mastermind/Inference/Human.hs#L359-L369) |
| [Naked pair](#naked-pair) | Two slots allow only the same two pegs: these pegs leave every other slot. | [`pairEliminations`](Mastermind/Inference/Human.hs#L387-L398) |
| [Hidden pair](#hidden-pair) | Two present pegs can only go in the same two slots: the other present pegs leave these slots. | [`pairEliminations`](Mastermind/Inference/Human.hs#L387-L398) |
| [Contradiction](#contradiction) | No code fits the grid and the clues. | [`refinePositions`](Mastermind/Inference/Human.hs#L345-L356) |
| [Determined code](#determined-code) | Every slot has one peg left: the code is known. | [`unambiguous`](Mastermind/Types.hs#L32-L38) |

The names of the singles and pairs are the ones Sudoku players use for the
same reasoning.

## Colors

These conclusions use the second number of every score, the color count.
The engine draws them until it knows all colors of the code.

### Swap gain and swap loss

Two guesses hold the same pegs except one, in any arrangement. If the
second one has one color more, the peg it brought in is present and the
peg it dropped is absent: a swap gain. If it has one color less, it is the
other way round: a swap loss. Each new round is compared with every earlier
round, not only with the previous one.

Drawn by [`learnColors`](Mastermind/Inference/Human.hs#L158-L172).

Example, secret 47591:

```
01234  0/2
12345  0/3   swap gain: 5 present, 0 absent
```

Round 2 drops 0, brings in 5, and gains a color. With the secret 40789,
round 2 would score 0/1 instead, a swap loss: 0 present, 5 absent.

### Swap tie

If two such guesses have the same color count, the dropped peg and the new
one share their status: both are present or both are absent. The engine
records the pair as a tie.

Drawn by [`learnColors`](Mastermind/Inference/Human.hs#L158-L172).

Example, secret 50678:

```
01234  0/1
12345  0/1   0 and 5 tied
```

Both pegs are present here, but the engine cannot tell yet.

### Tie resolution

Once one peg of a tie is known, the other one has the same status.

Drawn by [`propagateTie`](Mastermind/Inference/Human.hs#L208-L215), which
[`refineColors`](Mastermind/Inference/Human.hs#L174-L183) applies to every
tie.

Example, secret 97163:

```
01234  0/2
12345  0/2   0 and 5 tied
56789  0/3
16789  0/4   swap gain: 1 present, 5 absent; so 0 is absent
```

The only swap involving 0 left the color count unchanged, so the engine
learns that 0 is absent only through its tie with 5.

### Spent count

Subtract the present pegs of a guess from its color count. If nothing is
left, the unknown pegs of the guess are absent. The simplest case is a
guess without any colors.

Drawn by [`learnFromCount`](Mastermind/Inference/Human.hs#L191-L200), which
[`refineColors`](Mastermind/Inference/Human.hs#L174-L183) applies to every
round until nothing changes.

Example, secret 59123:

```
01234  0/3
12345  0/4   swap gain: 5 present, 0 absent
05678  0/1   6, 7 and 8 absent
```

Round 3 has one color, and 5 supplies it.

### Full count

If a guess still needs as many colors as it has unknown pegs, all of them
are present. The simplest case is a guess whose pegs are all in the code.

Drawn by [`learnFromCount`](Mastermind/Inference/Human.hs#L191-L200).

Example, secret 60718:

```
01234  0/2
12345  0/1   swap loss: 0 present, 5 absent
50678  2/4   6, 7 and 8 present
```

Round 3 has four colors. 0 supplies one and 5 none, so 6, 7 and 8 must
supply the other three.

### Last colors

The engine treats the whole alphabet as one more guess, with as many colors
as the code has positions. Once only that many pegs are not absent, all of
them are present.

Drawn by [`learnFromCount`](Mastermind/Inference/Human.hs#L191-L200),
applied to the alphabet by
[`refineColors`](Mastermind/Inference/Human.hs#L181).

Example, secret 56789:

```
01234  0/0   spent count: 0 to 4 absent; so 5 to 9 present
```

[Indispensable color](#indispensable-color) reaches the same conclusion; see
the [notes](#notes).

### Full palette

Once as many pegs are present as the code has positions, every other peg is
absent. The engine stops tracking colors, keeps only the colors of the code
in the grid, and resolves their positions from then on. If the alphabet has
exactly as many pegs as the code has positions, this holds before the first
guess.

Drawn by [`settle`](Mastermind/Inference/Human.hs#L90), and by
[`initialKnowledge`](Mastermind/Inference/Human.hs#L43-L49) at the start of
the game.

Example, secret 43210:

```
01234  1/5   01234  01234  01234  01234  01234
```

All five pegs of the guess are in the code (a full count), so 5 to 9 leave
the grid.

### Unplaceable color

A peg that no slot allows any more is absent.

Drawn by [`learnFromGrid`](Mastermind/Inference/Human.hs#L98-L109).

Example, secret 06387:

```
01234  1/2   0123456789  0123456789  0123456789  0123456789  0123456789
12345  1/1   0           26789       36789       46789       6789
```

Round 2 has no misplaced pegs, so each of its pegs is absent or where
round 2 put it ([in place or absent](#in-place-or-absent)): 1 can only be in
slot 1. That rules out round 1's placements 1, 2, 3 and 4 in slots 2, 3, 4
and 5, so round 1's one hit is 0 in slot 1
([residual clue](#residual-clue)). This takes the only slot left for 1, so 1
is absent. (5 is absent by a swap loss.)

### Indispensable color

A peg is present if the slots cannot all get different pegs without it. The
engine removes the peg from the grid and tries to give every slot a
different peg from its cell, a bipartite matching.

Drawn by [`learnFromGrid`](Mastermind/Inference/Human.hs#L98-L109), using
[`fillable`](Mastermind/Inference/Human.hs#L111-L113).

Example, pegs 0 to 3 in three positions (`--alphabet=0123 --positions=3`),
secret 103:

```
321  0/2   012  013  023
312  0/2   12   03   03
```

After round 2, slots 2 and 3 allow only 0 and 3. Without 0, both slots
would need 3, and without 3, both would need 0. So 0 and 3 are present.
(A [naked pair](#naked-pair) also removes them from slot 1.)

## Positions

These conclusions narrow the grid. Most of them work on clues, which come
from the first number of every score, the pegs in place.

### Struck color

A peg known to be absent leaves every slot.

Drawn by [`settle`](Mastermind/Inference/Human.hs#L94), which starts the
grid from the pegs not known to be absent.

Example, secret 47591, the swap gain from above:

```
01234  0/2   123456789  023456789  013456789  012456789  012356789
12345  0/3   23456789   3456789    1456789    1256789    1236789
```

Round 2 shows that 0 is absent, so 0 leaves all five slots. (Each round
also rules out its own placements, a [spent clue](#spent-clue).)

### In place or absent

If a guess has as many pegs in place as it has colors, none of its pegs is
misplaced: each one is either absent or exactly where the guess put it. So
each of its pegs leaves every other slot. Two such rounds that put the same
peg in different slots leave it no slot at all.

Drawn by [`refinePositions`](Mastermind/Inference/Human.hs#L331-L339).

Example, secret 06789:

```
01234  1/1   056789  156789  256789  356789  456789
```

0 can now only be in slot 1, 1 only in slot 2, and so on.

### Residual clue

As the engine learns, every clue sheds placements. A placement that the
grid no longer allows drops out. A confirmed placement drops out too, and
takes one hit with it. What remains is an exact count over the placements
that are still open.

Drawn by [`reduceClue`](Mastermind/Inference/Human.hs#L298-L318).

Example, secret 40312:

```
56789  0/0   01234  01234  01234  01234  01234
45678  1/1   4      0123   0123   0123   0123
56347  1/2   4      012    3      012    012
```

Round 1 shows that 5 to 9 are absent. Round 2's only placement left is 4
in slot 1, so 4 goes there. Round 3 needs one hit. Its pegs 5, 6 and 7 are
absent, and 4 is in slot 1, not in slot 4. So its residual clue needs one
hit from a single placement, 3 in slot 3.

### Spent clue

A clue without hits left rules out all of its placements. The simplest case
is a guess without pegs in place: none of its pegs is where the guess put
it.

Drawn by [`clueDeductions`](Mastermind/Inference/Human.hs#L400-L408),
applied by [`applyDeductions`](Mastermind/Inference/Human.hs#L371-L378).

Example, secret 21453:

```
12345  0/5   2345  1345  1245  1235  1234
```

All five pegs are in the code, but none is in place, so every slot loses
the peg that the guess put there.

### Full clue

A clue that needs a hit from every placement it has left confirms all of
them. A confirmed placement settles its slot, and its peg leaves every other
slot.

Drawn by [`clueDeductions`](Mastermind/Inference/Human.hs#L400-L408),
applied by [`applyDeductions`](Mastermind/Inference/Human.hs#L371-L378).

Example, secret 21453:

```
12345  0/5   2345  1345  1245  1235  1234
21345  2/5   2     1     45    35    34
```

Round 2 needs two hits. Round 1 already ruled out 3, 4 and 5 in slots 3, 4
and 5, so only 2 in slot 1 and 1 in slot 2 are left, and both must be
correct.

### Starved placement

A placement is ruled out if it would leave a clue short of hits. A peg in a
slot blocks every placement of the clue in the same slot with another peg,
and every placement of the same peg in another slot. If fewer placements
than the clue needs stay unblocked, the placement is impossible.

Drawn by [`leavesEnoughHits`](Mastermind/Inference/Human.hs#L380-L385),
applied by [`applyDeductions`](Mastermind/Inference/Human.hs#L371-L378).

Example, secret 21034:

```
56789  0/0   01234  01234  01234  01234  01234
25467  1/2   0123   01234  0134   01234  01234
```

5, 6 and 7 are absent, so round 2 needs one hit from 2 in slot 1 and 4 in
slot 3. Putting 4 in slot 1 would block both: it takes the slot of the
first placement and the peg of the second. The same holds for 2 in slot 3.

### Split count

Compare two clues that share placements. The shared placements supply at
most as many hits as either clue needs, and no more hits than there are
shared placements. They supply at least the hits that either clue cannot
get from its own placements. When both bounds agree, each clue splits into
exact counts: one for the shared placements and one for its own. The engine
compares every pair of clues, including derived ones, until no new clue
appears, and every rule that works on clues also uses the derived ones.

Drawn by [`compareClues`](Mastermind/Inference/Human.hs#L440-L466), called
by [`expandClues`](Mastermind/Inference/Human.hs#L410-L438).

Example, secret 12435:

```
12345  3/5   12345  12345  12345  12345  12345
21345  1/5   1      2      345    345    345
```

Both rounds put 3, 4 and 5 in slots 3, 4 and 5. These shared placements
supply at most one hit, because round 2 needs only one, and at least one,
because round 1 needs three but has only two placements of its own. So they
hold exactly one hit. Round 1's own placements, 1 in slot 1 and 2 in slot
2, hold two hits (a [full clue](#full-clue)), and round 2's own placements,
2 in slot 1 and 1 in slot 2, hold none (a [spent clue](#spent-clue)).

The same rule handles guesses that differ in one slot. If 01234 scores 2/3
and 01235 scores 1/2 (secret 03784), changing slot 5 cost a hit, so 4 is in
slot 5.

### Exclusive swap

Two clues with the same count differ in one placement each, and these two
placements exclude each other: they put different pegs in the same slot, or
the same peg in different slots. Because the counts are equal, either both
placements are hits or neither is. They cannot both be, so neither is.

Drawn by [`compareClues`](Mastermind/Inference/Human.hs#L461-L466).

Example, secret 03786:

```
01234  1/2   0123456789  0123456789  0123456789  0123456789  0123456789
01235  1/2   0123456789  0123456789  0123456789  0123456789  01236789
```

The guesses differ only in slot 5, and both have one peg in place. If 4
were right in slot 5, round 2 would need 5 there as well. So slot 5 holds
neither 4 nor 5. (The same two rounds also tie 4 and 5.)

### Naked single

A slot with one peg left is settled, and that peg leaves every other slot.

Drawn by [`collectDeductions`](Mastermind/Inference/Human.hs#L366).

Example, secret 21453:

```
12345  0/5   2345  1345  1245  1235  1234
14235  0/5   2345  135   145   125   1234
32541  0/5   245   135   14    125   234
34125  0/5   25    135   4     15    23
```

Every round scores 0/5, so each one only rules out its own placements. After
round 4, slot 3 has only 4 left, so 4 leaves slots 1 and 5.

### Hidden single

A present peg with only one slot left goes there, and the other pegs leave
that slot. An unknown peg may be absent, so this needs a present one.

Drawn by [`collectDeductions`](Mastermind/Inference/Human.hs#L367).

Example, secret 01794:

```
01234  3/3   056789  156789  256789  356789  456789
12345  0/2   0       16789   26789   36789   46789
```

Round 1 has no misplaced pegs, so 0 can only be in slot 1
([in place or absent](#in-place-or-absent)). Round 2 swaps 0 for 5 and loses
a color, so 0 is present (a swap loss). 0 goes in slot 1, and 6, 7, 8 and 9
leave that slot.

### Naked pair

If two slots allow the same two pegs and nothing else, these slots use up
both pegs, and the two pegs leave every other slot.

Drawn by [`pairEliminations`](Mastermind/Inference/Human.hs#L387-L398),
reading the grid by slot, called by
[`collectDeductions`](Mastermind/Inference/Human.hs#L368).

Example, secret 21453:

```
12345  0/5   2345  1345  1245  1235  1234
53124  0/5   234   145   245   135   123
32514  0/5   24    15    24    35    13
```

After round 3, slots 1 and 3 allow only 2 and 4, so 4 leaves slot 2 and 2
leaves slot 5.

### Hidden pair

If two present pegs can only go in the same two slots, these slots hold
them, and every other present peg leaves the two slots.

Drawn by [`pairEliminations`](Mastermind/Inference/Human.hs#L387-L398),
reading the grid by peg, called by
[`collectDeductions`](Mastermind/Inference/Human.hs#L368).

Example, secret 21453:

```
12345  0/5   2345  1345  1245  1235  1234
15234  0/5   2345  134   145   125   123
53124  0/5   23    14    45    15    23
```

Once round 3 rules out its own placements, 2 and 3 can only go in slots 1
and 5. So 4 leaves slot 1, and 1 leaves slot 5.

## Outcomes

### Contradiction

No code fits if a slot has no peg left, if a present peg has no slot left,
or if a clue needs more hits than it has placements left, or has more
confirmed placements than hits. The scores of a real game come from the
secret, so the history never contradicts itself. The full-screen interface
uses this to check the draft: it fixes the pegs of the draft in the grid
and runs the inference again. With `--hints`, a contradiction shows as
"These tentative placements conflict with the scored history."

Drawn by [`refinePositions`](Mastermind/Inference/Human.hs#L345-L356),
called by [`previewPositions`](Mastermind/Inference/Human.hs#L59-L60).

Example, secret 12435, the history of the [split count](#split-count):

```
12345  3/5   12345  12345  12345  12345  12345
21345  1/5   1      2      345    345    345
draft 12534  contradiction
```

One of 3 in slot 3, 4 in slot 4 and 5 in slot 5 is a hit. The draft uses
only pegs that the grid allows, but none of these three placements.

### Determined code

Once every slot has one peg left, the code is known. The game ends right
then, even if that code was never played.

Drawn by [`unambiguous`](Mastermind/Types.hs#L32-L38), checked by
[`playRounds`](Main.hs#L131-L139).

Example, secret 21453:

```
12345  0/5   2345  1345  1245  1235  1234
21345  2/5   2     1     45    35    34
21534  2/5   2     1     4     5     3
```

Round 3 needs two hits, and 2 in slot 1 and 1 in slot 2 supply both. Its
residual clue is spent, so 5, 3 and 4 are not in slots 3, 4 and 5. Every
slot is down to one peg, and the game ends without playing 21453.

## Putting it together

In the default game, the engine opens with 01234 and usually continues with
12345. With the secret 01865, these two rounds already chain eight kinds of
conclusions:

```
01234  2/2   056789  156789  256789  356789  456789
12345  1/2   0       16789   26789   36789   5
```

1. [In place or absent](#in-place-or-absent): round 1 has no misplaced pegs,
   so 0 can only be in slot 1, 1 only in slot 2, and so on up to 4 in slot
   5.
2. [Swap tie](#swap-tie): round 2 swaps 0 for 5 and keeps two colors, so 0
   and 5 are tied.
3. [Residual clue](#residual-clue): round 2 puts 1, 2, 3 and 4 into slots
   that round 1 ruled out for them, which leaves one hit among a single
   placement, 5 in slot 5.
4. [Full clue](#full-clue): 5 goes in slot 5.
5. [Unplaceable color](#unplaceable-color): 4 could only be in slot 5, so 4
   is absent.
6. [Indispensable color](#indispensable-color): slot 5 needs 5, so 5 is
   present.
7. [Tie resolution](#tie-resolution): 0 is tied to 5, so 0 is present too.
8. [Hidden single](#hidden-single): 0 can only be in slot 1, so it goes
   there.

## Notes

- Two rules never draw a conclusion that no other rule draws:
  - The full clue case of
    [`clueDeductions`](Mastermind/Inference/Human.hs#L407). For a clue that
    needs every placement it has left,
    [`leavesEnoughHits`](Mastermind/Inference/Human.hs#L380-L385) keeps only
    the pegs that are compatible with all of these placements, which is
    exactly what confirming them does.
  - Last colors. Once only as many pegs are not absent as there are
    positions, removing any one of them leaves too few pegs for the slots,
    so the indispensable color rule marks all of them present as well.
- A hidden pair fills its two slots, but it removes only the other
  *present* pegs from them. While the colors are still being discovered,
  unknown pegs stay. With pegs 0 to 5 in four positions and the secret
  2034, the rounds 5301 (0/2), 5320 (0/3) and 4102 (0/3) leave the grid
  `023  025  345  345`. 0 and 2 fill slots 1 and 2, but the unknown pegs 3
  and 5 stay there.
