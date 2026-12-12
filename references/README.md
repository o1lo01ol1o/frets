# Research references

Papers the project builds on, each in its own directory with the source file and a `NOTES.md` that
says what the paper defines and how this repository uses it.

## Relational PK-Nets

- Paper: Alexandre Popoff, Moreno Andreatta and Andrée Ehresmann, *Relational PK-Nets for
  Transformational Music Analysis*, arXiv:1611.02249v1 (2 November 2016), 19 pages.
- Source: <https://arxiv.org/abs/1611.02249v1> (HTML: <https://arxiv.org/html/1611.02249v1>)
- DOI: <https://doi.org/10.48550/arXiv.1611.02249>
- Local copy: `references/arXiv-1611.02249v1/relational-pk-nets.pdf`
- SHA-256: `a94b2216d5deafcfb7304f518a5f9dcbe7e9571d9faa1440269a065e752ae678`
- Retrieved: 2026-12-09
- Notes: `references/arXiv-1611.02249v1/NOTES.md`
- Used by: the formal layer under `agda/Tonnetz/` (see "Formal Layer (Agda)" in `AGENTS.md`).

The paper is distributed under the arXiv non-exclusive distribution licence 1.0
(<https://arxiv.org/licenses/nonexclusive-distrib/1.0/>). That licence lets arXiv distribute the
paper; it does not give anyone else the right to redistribute it. The local copy is for study. Do
not publish it with the repository without the authors' permission; the links above are the
citable source.

## Cited without a local copy

These two are the sources of the "line of sharps" in `agda/Tonnetz/Signature.agda`. Neither was
read in full for this work: the attributions below rest on their abstracts and on secondary
sources (checked 2026-12-09), and every statement the project relies on is proved in
`agda/Tonnetz/Proof/Signature.agda`.

- John Clough and Jack Douthett, "Maximally Even Sets", *Journal of Music Theory* 35 (1991),
  93-173. The J-function ⌊(12k + m)/7⌋ gives the diatonic scale and its rotations; the major scale
  is m = 5. Our `sound` and `evenScale` are that function.
- Julian Hook, "Signature Transformations", in *Music Theory and Mathematics: Chords, Collections,
  and Transformations* (University of Rochester Press, 2008), 137-160. Adding sharps to the key
  signature generates a cyclic group of order 84 that contains both the chromatic and the diatonic
  transpositions. Our line is that group before octaves are identified. The identities "twelve
  sharps are one step" and "seven sharps are a semitone" are derived and proved here; we have not
  checked how the chapter states them.

For the tilings other than the cut (`Data.Tonnetz.Multigrid`, `Tonnetz.Inflation`). The citations
were checked against catalogue records and abstracts on 2026-12-09; the papers themselves were
not read, and the code was written from the method, not from them.

- N. G. de Bruijn, "Algebraic theory of Penrose's non-periodic tilings of the plane, I and II",
  *Indagationes Mathematicae (Proceedings)* 84 (1981), 39-66. The pentagrid: a Penrose tiling as
  the dual of five families of parallel lines. Our multigrid is that construction with any number
  of grids, any spacings, and lines allowed to meet more than two at a time.
- F. Gähler and J. Rhyner, "Equivalence of the generalised grid and projection methods for the
  construction of quasiperiodic tilings", *Journal of Physics A* 19 (1986), 267-277. Grids and
  cut-and-project give the same tilings. Our test that four grids reproduce the shipped cut is
  one case of it.
- The Ammann–Beenker substitution rule is well known, but we did not find and copy a statement of
  it; the rule in `Tonnetz.Inflation` was derived here and is justified only by its tests.
