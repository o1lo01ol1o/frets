# Move the crossing, keep the landing

*A study of the December 2026 Tonnetz work in this checkout*

I would build a phrase editor around **choosing when to switch between
two lines of seventh chords**. Start on the lower line, switch to the
upper one once, and finish on the upper line.
Drag the crossing left or right. Every position sounds a different phrase
and lands on the same four keys.

Try **Crossing** with the slider at its two ends, or compare the first and
last crossings in the [MIDI and MP3 collection](tonnetz-studies.zip).
Start on Cmaj7 and finish on E♭m7/D♭. In the first version C rises to D
immediately. In the last
version the bass goes through B before rising to D♭. A repeated chord in
the score lasts another pulse. Both phrases end on MIDI 61, 63, 66, 70.

| Crossing | From line 0 | To line 1 | Held | Union |
|---|---|---|---|---|
| 1 | Cmaj7 | Em7/D | Em | Cmaj9 |
| 2 | C7 | Eø7/D | E° | C9 |
| 3 | Cm7 | E♭maj7/D | E♭ | Cm9 |
| 4 | Cm7 | E♭7/D♭ | E♭ | Cm7(♭9) |
| 5 | Cø7 | E♭m7/D♭ | E♭m | Cø7(♭9) |
| 6 | Bmaj7 | D♯m7/C♯ | D♯m | Bmaj9 |

The last two destinations are enharmonic. The player labels pitch classes
consistently on the two lines and displays the actual pitches on playback.
The union in this table is compact. **Ninths** raises its ninth one octave
to separate the five voices. The crossing itself always plays four voices.

## What changed in the formal model

This study builds on the December 9–10 modules described in the project's
[paper notes](../../references/arXiv-1611.02249v1/NOTES.md).

* [PKNet](../../agda/Tonnetz/PKNet.agda) has an instrument `R : Δ → V`,
  a musical action `S : C → V`, a choice `F : Δ → C` and a natural
  labelling `φ : R ⇒ S ∘ F`. Changing the form pulls choices back.
  Changing the context pushes them forward. The strict definition is the
  starting point of [Relational PK-Nets](https://arxiv.org/abs/1611.02249).
  Full lax relational semantics would be an additional construction.
* [Presented](../../agda/Tonnetz/Presented.agda) makes the equations of
  the tiles explicit. The four-axis boards admit commuting translations.
  The [honeycomb](../../agda/Tonnetz/Proof/Triads.agda) admits
  noncommuting P, L and R, with `PLRPLR` closing around a common tone.
  Register matters. From C4, `(PL)³` brings the root back to C3.
* [Sorted](../../agda/Tonnetz/Sorted.agda) gives moves a source and
  target kind. A chord can now determine which next moves make sense.
  [Sevenths](../../agda/Tonnetz/Proof/Sevenths.agda) uses four kinds,
  nine reversible generators and five face types. It already proves
  closure on corners and on absolute voicings, the notes held by each
  tile, and a particular ii–V–I. This is the most useful change for
  composition.

### Going from music to a board

In **Set**, naturality induces a functor `∫R → ∫S` over `F`. A place
`(d,r)` goes to `(F d, φ_d r)`. An arrow in `∫S` specifies both the
transformation and the musical object it acts on. This gives a precise
place to start the reverse construction. See Popoff and Andreatta's
[Hidden Categories, section 3](https://arxiv.org/pdf/2311.18371#page=6).
The category alone does not choose a unique planar embedding.

1. Select the objects and elementary arrows a player can distinguish.
   Keep the edge witness, including which voice moved. Taking every
   composite as an edge loses the useful notion of a one-step gesture.
2. Select boundary equations. In the experiment below, the candidates are
   chordless 3- and 4-cycles. Check that the signed transport of each
   individual voice closes. For a presented form, require a derivation
   of the relation or explicitly introduce a new presentation.
3. Check how faces meet. Two faces per edge, circular vertex links,
   connectivity and orientability give a closed orientable surface.
   Euler characteristic zero then identifies a topological torus.
   This argument leaves lengths, angles and the drawing to be chosen.
4. Choose what to unwrap. An octave, a change of inversion and a turn
   of the drawing need not be the same period. Retain the ordered path
   for timing, re-articulation, modulation and undo.

For a map between boards, ask where each elementary gesture goes and
how each tile equation is realized by a sequence of replacements in the
target. The `Choice.keeps` condition in the presentations expresses the
second requirement. A functor on musical objects alone leaves the player
without a particular way to perform the mapped gesture.

### One labelling gives two ways to play a face

Take the face poset `K`, with arrows from a subface to a containing
face. Include the discrete vertices by `i : V → K`. A vertex chord is a
subset of a fixed pitch universe, ordered by inclusion. For the chord
labelling `N`, the [pointwise Kan extension formula](https://www.sas.rochester.edu/mth/sites/doug-ravenel/otherpapers/Riehl-CTC.pdf#page=212)
has a direct musical reading.

* `Lan_i N` on a face is the **union** of its vertex chords, the smallest
  collection containing them all. Spread two fingers to hear that colour.
* `Ran_{iᵒᵖ} N` on the same face is the **intersection**, the largest
  collection the player can sustain throughout. Press and hold to latch it.

On the Cm7 → E♭maj7/D edge these give Cm9 and E♭ major. The held notes
shrink and the union grows as more vertices are included, which explains
the opposite variance. Specify the pitch universe before taking these
extensions. Equal pitch classes can occupy different registers.

## A complete invariant for the seventh board

[SeventhRoutes.lagda.md](SeventhRoutes.lagda.md) proves the following
against the existing `sevenths` presentation. For parallel typed paths,
starting at the same point,

> **The tile and backtracking equations identify the paths if and only
> if their final column and unrolled integer line agree.** Every requested
> pair of coordinates is reachable for every target kind.

The three falling edges give a spanning tree on the four kinds. Transport
the other moves along that tree to loops at major seventh. The five face
relations leave just two commuting loops, changing column and line.
The proof builds a path home from every point, proves each step respects
it, and cancels that common suffix. `project-route` relates the result to
the original `Cell` action. `additive` proves that summaries add when
paths concatenate. The unrestricted groupoid is equivalent to the
one-object group ℤ². This describes the class of a path. A recording
also needs its representative.

For example, go from major seventh to dominant to minor, then rotate the
old root up a tone into the new seventh. Repeat four times. The column,
lowest role and **exact voicing** return. The line advances by four.
`different-arrow` proves that no sequence of these equations deletes the
loop. This gives a concrete reason to offer a separate **winding** control.

### Why the crossing works

On the free path category of successive ninths, reading the two ends of
each crossing gives two functors into the seventh presentation. The
crossings are the components of a natural transformation. For each beat,
crossing now and taking the upper step equals taking the lower step and
crossing later. A triangle makes one of those horizontal steps the
identity. A square changes both parts. `crossing` proves these five
equations. `slide` and `phrase-sounds` extend the result to phrases of
arbitrary length for every starting voicing. Composing with an unchanged
prefix and suffix lets the editor replace just one segment.

The five-beat phase repeats with a transposition. Use the infinite chain
for absolute pitch, or a cycle of 60 sites for pitch classes. The
geometric return of a cursor is a musical event in its own right.

### How much freedom does a cadence have?

**Cadence** enumerates paths without repeated `Corner` values, from
root-position Dm7 at column 2, line 4 to root-position Cmaj7 at column 0.
The optional pin is the exact G7/D voicing D4 F4 G4 B4. Every edge below
is present in the current drawn patch.

| Moves | All | With G7/D | End on line 0 | End on line 4 |
|---|---:|---:|---:|---:|
| 4 | 1 | 1 | 1 | 0 |
| 5 | 8 | 4 | 8 | 0 |
| 6 | 34 | 14 | 33 | 1 |

At this budget the 42 paths winding once form a connected graph with
66 reversible single-face edits. Pinning G7/D leaves 19 connected paths
and 26 edits. The other path stays on one line throughout, going
Dm7 → Dø7 → D♭maj7 → D♭7 → D♭m7 → D♭ø7 → Cmaj7. The **No turn** control
changes class explicitly. The connectivity counts are finite searches.
The Agda result permits intermediate paths of arbitrary length and makes
no guarantee about preserving a pin during a rewrite.

## Deriving three boards and their circuits

[Study.hs](Study.hs) stacks `k` thirds on each degree of the major scale,
takes all twelve transpositions and identifies equal pitch-class sets.
An edge replaces one pitch class by one a semitone or tone away. The
finite checks use the extracted scale, moves, voicings and boards.

| Stack | Vertices | Edges | Triangles | Quadrilaterals | Result of this rule |
|---|---:|---:|---:|---:|---|
| 3, including diminished | 36 | 84 | 24 | 24 | Torus |
| 4 | 48 | 108 | 24 | 36 | Existing seventh board modulo register |
| 5 | 60 | 60 | 0 | 0 | One cycle |
| 6 | 72 | 156 | 24 | 60 | Torus |

On these three surfaces a triangle holds `k−1` pitches and a
quadrilateral holds `k−2` at pitch-class level. For `k = 4` both the
edge set and every face boundary match the existing
extraction. The 3- and 6-note results are additional finite constructions.
Adding the three fully diminished sevenths to the four-note palette
produces 51 vertices. Now 24 edges lie in two faces, 84 in three and 24
in four. Such a chord can offer a branch selector. Flattening all these
options into ordinary adjacent polygons would hide the ambiguity.

**A general way to find the next instrument** is to mark each edge whose
union is a stack with one extra note. Join the two marked edges across
each face. For each of the three surfaces, every face has exactly two
such edges and the result is one circuit.

* The 36-triad surface gives **48** marked edges. Their unions run
  through the seventh chords on one line of the existing board.
* The 48-seventh surface gives **60**. These are precisely the changes
  of lowest role. Their unions give all the ninths once. Their
  intersections give all 36 triads. Each step on the circuit holds the
  shared triad or moves it by one permitted edge.
* The 72 six-note chords give **84**. Their unions are the twelve major
  scales, with **seven different edges per scale**. Retain the edge
  identity to preserve where the player is in the cycle.

These are computations for a particular choice of musical arrows and
faces. I have not established priority for the graphs in the literature.

### Two ways to edit the honeycomb

**C pedal** puts the diminished triad `{p−3, p, p+3}` inside the
honeycomb cell holding pitch `p`. For C that is A°. It connects to Cm,
A♭, F and Am. Two triangles and two quadrilaterals fill the original
boundary exactly. Try C → Cm → A° → Am → C. C4 lasts the entire phrase.
E4 falls and returns while G4 rises to A4 and returns. Fix the downbeat
and direction around the rim. Play the rim or replace one stretch with a
visit to A°. Nine reversible edits connect the seven resulting paths.

There is a second way to move between boards. Intersect the three chords
on each seventh triangle. The labels are the 24 major and minor triads.
Join labels with two pitches in common and the 36 PLR pairs reappear.
L from C to Em has a pivot at Cmaj7. R from C to Am has a pivot at Am7.
P from C to Cm has **two bridges**, C7 → Cm7 and Am7 → Aø7. Both keep C
and G. A finger on B♭ or A chooses the bridge. Model that as a relation
with witnesses. When composing choices, match the intermediate voicing
before ranking the alternatives.

## Cyclotomic controls

The present boards already have cyclotomic coordinates.
[Inflation](../../agda/Tonnetz/Inflation.agda) implements turns for
`Φ₈ = X⁴+1`, `Φ₅ = X⁴+X³+X²+X+1` and `Φ₁₂ = X⁴−X²+1`.
Their integer modules have rank four. A choice of star, a patch selection
and a substitution rule are separate data. See Baake and Grimm on
[cyclotomic model sets](https://arxiv.org/pdf/1205.3633#page=11).

### Five and seven

The unique descending ninth walk begins
**Cmaj9 → C9 → Cm9 → Cm7(♭9) → Cø7(♭9) → Bmaj9**.
One voice falls a semitone per step, in the order seventh, third, ninth,
fifth, root. Number the voices in stacked-thirds order from zero. The
indices `3,1,4,2,0` step by −2 modulo 5. The star therefore comes from
voice leading. The player draws it across the five spoke tips of one
actual Penrose sun. The current patch contains eight such sites. The star
segments are performance controls across the tiles, distinct from the
edges of the rhombi.

The scale version lowers **B E A D G C F** from a C-major collection.
In scale order the indices `6,2,5,1,4,0,3` step by +3 modulo 7. The first
change takes C major to F major, the second to B♭ major. Twelve steps
return the collection in a different register. All seven voices return
one octave down after 84 steps.

For either prime `n`, let `e_j = ζₙʲ`. The map from integer counts of the
`n` directions to `ℤ[ζₙ]` forgets exactly the diagonal vector and its
multiples, since `Φₙ = 1+X+…+Xⁿ⁻¹`. One lap closes the star and lowers
every voice one semitone. Record the turn count alongside the phase.
This is a concrete use for [Indexed](../../agda/Tonnetz/Indexed.agda).

**Five against seven** runs the five-voice walk down and the scale walk
up. At 35 changes the first has shifted −7 semitones, the second +5.
Both are in F, an octave apart in their transpositions. The MIDI study
plays the two changing notes between opening and closing ninths.

For a full [sevenfold rhombus board](https://link.springer.com/article/10.1007/s12210-023-01176-y)
use six independent integer coordinates and rhombus angles π/7, 2π/7
and 3π/7. A seven-point star can already be a controller. A simple
seven-edge cycle cannot bound a patch of edge-to-edge quadrilaterals,
since the sum of their perimeters has even parity. Keep the extra
coordinates out of the four-axis API until it can carry the full rank.

### Twelve pulse interlock

A rhythmic tiling and a spatial tiling impose different tests. On
`ℤ/12` take `A = {0,1,2,6,7,8}` and `B = {0,3}`. The mask product
`(1+X+X²)(1+X⁶)(1+X³)` contains each power from zero to eleven once.
This is the [rhythmic tiling criterion](https://arxiv.org/pdf/2107.04108#page=4).
It is a periodic interlock. At pulse `j`, sound the departure corner and
step along `ζ₁₂ʲ`. The two players' walks close by opposite pairs.

Both walks occur on the current twelvefold patch, starting at `e₃` and
zero. They share exactly one vertex. Enumerate six starting points and
two directions on each extracted PLR hexagon. Eight of the 144 pairs
admit a single integer root labelling. Four also agree on quality at
the shared vertex. With base E4 and axis labels `(0,−4,−3,−4)` they read

* **C4 common** — C, Cm, A♭, Fm, F, Am.
* **E4 common** — Em, C, Am, A, C♯m, E.

The two parts trade groups of three pulses. The labelling is certified
on these two walks only. Extending a fixed P and L across a commuting
rhombus would violate its equation. As a negative test,
`{0,1,4,5,8,9}` and its translate by two also tile time and close in
the lattice, yet the first directed walk occurs nowhere on this finite
patch. The geometry check matters.

An alternative gesture is to flip the three rhombi inside either circuit.
The other possible internal vertex raises the default root label by one
semitone in each case. Audition that vertex as a separate part while
holding the boundary. This local retessellation need not be selected
by the original multigrid offsets.

## What to build next

1. **Keep the performance and its class.** An ordered event carries a
   source, a typed directed step or hold, and a duration. Keep the key,
   register and tuning at the anchor. Return both the raw route and the
   two-integer invariant when applicable. The existing
   [sequencer](../../packages/fretboard-thoery/src/Data/Tonnetz/Sequencer.hs)
   canonicalizes vertex selections as sets and takes four coordinate
   entries. That is useful for masks. Repetition and order need their
   own representation.
2. **Make the crossing the first backend operation.** Given a route and
   a pin, return legal one-face replacements with their old and new
   arcs, common pitches, lifting information and timed note spans.
   Distinguish an unavailable lift from a legal hold. Keep this in
   Agda and Haskell. Reuse
   [Playback](../../packages/fretboard-thoery/src/Data/HarmonicAnalysis/Playback.hs)
   for MIDI. The client can select, display and play returned alternatives.
   The proof belongs with the extracted step vocabulary if this graduates
   to an app feature. No new endpoint is registered by the study.
3. **Give the player two guide fingers.** Boland and Hughston's
   [2026 construction](https://arxiv.org/pdf/2604.19960#page=8)
   takes root, third and seventh in a single key. The cyclic difference
   set `{0,2,6}` modulo seven contains each nonzero ordered difference
   once, so every pair of distinct scale tones selects one shell.
   D–F–B–E selects Dm7, G7, Cmaj7 by successive pairs. Use the seventh
   board to fill in the connecting motions. The unique rising in-key
   walk from Cmaj7 goes through Em7, G7, Bø7, Dm7, Fmaj7 and Am7 to
   Cmaj7 in first inversion. Four laps raise all voices one octave.
   Reversing the first four edges gives exactly the shortest cadence
   above, including the two passing chords.
4. **Let the player choose what a return restores.** In
   [KeyPath](../../agda/Tonnetz/Proof/KeyPath.agda), re-tonicising by
   `[2,2,3]` and by `[7]` reaches the same tile at pitches 73 and 72
   from MIDI 60. Save the original state for undo. A useful next test
   with [pure tuning](../../agda/Tonnetz/Tuning.agda) would compare four
   fifths reduced by two octaves with one pure major third. Their ratio
   is 81/80. Let the player hear the residual or explicitly retune it.
   Partial and weighted alternatives fit the relational direction in
   [Popoff's May 2026 thesis abstract](https://irma.math.unistra.fr/soutenances/soutenance-formalisation-categorielle-des-reseaux-transformationnels-musicaux.html).

## Reproduce the study

From the repository root in the project development shell, with Cabal
dependencies available, run

```sh
agda-check
agda2hs-drift-check
agda --library-file="$PWD/.agda/libraries" -i docs/tonnetz-study docs/tonnetz-study/SeventhRoutes.lagda.md
cabal build fretboard-thoery:lib:fretboard-thoery
cabal exec -- runghc -idocs/tonnetz-study docs/tonnetz-study/Play.hs
cabal test fretboard-thoery:fretboard-thoery-test --test-show-details=always --test-options='-p Tonnetz'
```

The literate proof is a standalone study checked explicitly by the third
command. The production `All` target is unchanged. [Play.hs](Play.hs)
first runs the finite checks. It then writes the player and MIDI clips
to the ignored `generated/tonnetz-study/` directory. The six `crossing-*`
files follow the table in order. `ninths-turn` covers one five-step
turn and `ninths` covers all twelve. `heptagram` covers twelve scale
changes. `five-seven` is the contrary-motion duet. `spiral` runs four
seven-step inversion cycles. `c-pedal`, `cadence`, `chromatic` and
`interlock` are the other short examples. The accompanying MP3s are
separate listening copies rendered from the MIDI with a synthesized
keyboard tone and two seconds of decay.

The player consumes only precomputed choices, positions, pitches,
frequencies and timings. Equal temperament and straight pulses are
listening choices for the study. The export parses and reserializes the
renderer output to remove a duplicate MIDI end-of-track marker, then
checks event equality and a warning-free parse. The production renderer
and generated Haskell sources are unchanged.
