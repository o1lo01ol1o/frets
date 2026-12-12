{-# OPTIONS --erasure #-}
-- Keys that depend on the path played.
--
-- Paths of tonicisations act on keys.  This module proves:
--
--   * tonicising a tile does not change its pitch (`tonicise-keeps-pitch`);
--   * a path shifts the tonic by the sum of its intervals, each measured from
--     the tonic of the moment (`tonicNet`);
--   * so the key reached depends on the path and not on where it ends
--     (`key-not-from-place`): two paths that end on the same tile can leave
--     that tile sounding different pitches;
--   * the difference is exactly the failure of the diatonic readout to be
--     natural (`detour`), and paths of octaves never cause one
--     (`octave-keeps-key`);
--   * the name each tile has in the current key is a PK-net indexed by the
--     paths played (`keyPathNet`).
module Tonnetz.Proof.KeyPath where

open import Haskell.Prelude
open import Haskell.Law.Num.Integer
  using ( addInteger-assoc; addInteger-comm; addInteger-idˡ; addInteger-idʳ
        ; n-n≡0-Integer )
open import Agda.Builtin.Int using (pos)
open import Level using (0ℓ)
open import Relation.Binary.PropositionalEquality using (sym; trans; cong; subst)

open import Categories.Category.Instance.Sets using (Sets)

open import Tonnetz.Action
  using (Mon; Action; Hom; asCategory; actionForm; actionContext; equivariantNet)
open import Tonnetz.Diatonic
open import Tonnetz.History using (historyForm; historyContext; historyNet)
open import Tonnetz.Indexed using (IndexedPKNet)
open import Tonnetz.KeyPath
open import Tonnetz.PKNet using (PKNet)
open import Tonnetz.Proof.Arith using (add-sub; sub-add; sub-cancel; sub-sub; sub-shift)
open import Tonnetz.Proof.Diatonic using (realise-octaves)
open import Tonnetz.Proof.Lattice using (transpositions; pitches)

-- Tonicising a tile leaves its pitch alone.
tonicise-keeps-pitch
  : (scale : Heptatonic) (steps : Integer) (state : KeyState)
  → pitchInKey scale (tonicise scale steps state) (steps + anchor state)
    ≡ pitchInKey scale state (steps + anchor state)
tonicise-keeps-pitch scale steps state =
  trans
    (cong (λ here → realise scale here + (intervalSize scale steps 0 + tonic state))
      (n-n≡0-Integer (steps + anchor state)))
    (trans
      (sym (addInteger-assoc (realise scale 0) (intervalSize scale steps 0) (tonic state)))
      (trans
        (cong (_+ tonic state) (sub-add (realise scale (steps + 0)) (realise scale 0)))
        (trans
          (cong (λ here → realise scale here + tonic state) (addInteger-idʳ steps))
          (cong (λ here → realise scale here + tonic state)
            (sym (add-sub steps (anchor state)))))))

toniciseAt-keeps-pitch
  : (scale : Heptatonic) (tile : Integer) (state : KeyState)
  → pitchInKey scale (toniciseAt scale tile state) tile ≡ pitchInKey scale state tile
toniciseAt-keeps-pitch scale tile state =
  subst
    (λ here → pitchInKey scale (toniciseAt scale tile state) here ≡ pitchInKey scale state here)
    (sub-cancel tile (anchor state))
    (tonicise-keeps-pitch scale (stepInKey state tile) state)

-- Before anything is played, a tile sounds what the diatonic tiling gives it
-- (Tonnetz.Diatonic.diatonicPitchAt).
initial-key-reads
  : (scale : Heptatonic) (base tile : Integer)
  → pitchInKey scale (initialKey base) tile ≡ realise scale tile + base
initial-key-reads scale base tile =
  cong (λ here → realise scale here + base) (addInteger-idʳ tile)

-- Playing one path and then another is playing them joined.
tonicisePath-++
  : (scale : Heptatonic) (first second : List Integer) (state : KeyState)
  → tonicisePath scale (first ++ second) state
    ≡ tonicisePath scale second (tonicisePath scale first state)
tonicisePath-++ scale []             second state = refl
tonicisePath-++ scale (steps ∷ rest) second state =
  tonicisePath-++ scale rest second (tonicise scale steps state)

private
  ++-[] : (path : List Integer) → path ++ [] ≡ path
  ++-[] []             = refl
  ++-[] (steps ∷ rest) = cong (steps ∷_) (++-[] rest)

  ++-assoc : (x y z : List Integer) → (x ++ y) ++ z ≡ x ++ (y ++ z)
  ++-assoc []       y z = refl
  ++-assoc (n ∷ x) y z = cong (n ∷_) (++-assoc x y z)

-- Paths, joined end to end.  `later ∙ earlier` plays `earlier` first.
paths : Mon
paths = record
  { Carrier = List Integer
  ; ε       = []
  ; _∙_     = λ later earlier → earlier ++ later
  ; ∙-assoc = λ x y z → sym (++-assoc z y x)
  ; ∙-idˡ   = ++-[]
  ; ∙-idʳ   = λ _ → refl
  }

-- Paths acting on keys.
keyStates : Heptatonic → Action paths
keyStates scale = record
  { Points = KeyState
  ; act    = tonicisePath scale
  ; act-ε  = λ _ → refl
  ; act-∙  = λ later earlier state → tonicisePath-++ scale earlier later state
  }

-- The tonic after a path: moved by the path's key shift.
tonic-after
  : (scale : Heptatonic) (path : List Integer) (state : KeyState)
  → tonic (tonicisePath scale path state) ≡ keyShift scale path + tonic state
tonic-after scale []             state = sym (addInteger-idˡ (tonic state))
tonic-after scale (steps ∷ rest) state =
  trans (tonic-after scale rest (tonicise scale steps state))
    (sym (addInteger-assoc (keyShift scale rest) (intervalSize scale steps 0) (tonic state)))

-- The tile that is the tonic after a path: moved by the steps travelled.
anchor-after
  : (scale : Heptatonic) (path : List Integer) (state : KeyState)
  → anchor (tonicisePath scale path state) ≡ travelled path + anchor state
anchor-after scale []             state = sym (addInteger-idˡ (anchor state))
anchor-after scale (steps ∷ rest) state =
  trans (anchor-after scale rest (tonicise scale steps state))
    (sym (addInteger-assoc (travelled rest) steps (anchor state)))

keyShift-++
  : (scale : Heptatonic) (first second : List Integer)
  → keyShift scale (first ++ second) ≡ keyShift scale second + keyShift scale first
keyShift-++ scale []             second = sym (addInteger-idʳ (keyShift scale second))
keyShift-++ scale (steps ∷ rest) second =
  trans (cong (_+ intervalSize scale steps 0) (keyShift-++ scale rest second))
    (addInteger-assoc (keyShift scale second) (keyShift scale rest) (intervalSize scale steps 0))

-- The transposition a path performs on the tonic.
keyShiftHom : Heptatonic → Hom paths transpositions
keyShiftHom scale = record
  { map   = keyShift scale
  ; map-ε = refl
  ; map-∙ = λ later earlier → keyShift-++ scale earlier later
  }

-- The tonic's pitch is a PK-net: playing a path transposes it by the path's
-- key shift.  The choice is defined on paths.
tonicNet : (scale : Heptatonic) → PKNet (actionForm (keyStates scale)) (actionContext pitches)
tonicNet scale =
  equivariantNet (keyShiftHom scale) (keyStates scale) pitches tonic
    (λ path state → tonic-after scale path state)

-- The choice cannot be defined on places instead.  In the major scale, going
-- up a third, a third and a fourth ends on the same tile as going up an
-- octave, a semitone higher.
thirdsThenFourth : List Integer
thirdsThenFourth = 2 ∷ 2 ∷ 3 ∷ []

octave : List Integer
octave = 7 ∷ []

same-tile
  : anchor (tonicisePath major thirdsThenFourth (initialKey 60))
    ≡ anchor (tonicisePath major octave (initialKey 60))
same-tile = refl

different-keys
  : (tonic (tonicisePath major thirdsThenFourth (initialKey 60)) ≡ 73)
  × (tonic (tonicisePath major octave (initialKey 60)) ≡ 72)
different-keys = refl , refl

-- So the same tile sounds a different pitch after the two paths: here the
-- third above the new tonic.
same-tile-different-pitch
  : (pitchInKey major (tonicisePath major thirdsThenFourth (initialKey 60)) 9 ≡ 77)
  × (pitchInKey major (tonicisePath major octave (initialKey 60)) 9 ≡ 76)
same-tile-different-pitch = refl , refl

-- No rule that gives the key from the tile reached agrees with every path.
key-not-from-place
  : (keyAt : Integer → Integer)
  → ((path : List Integer)
      → tonic (tonicisePath major path (initialKey 0))
        ≡ keyAt (anchor (tonicisePath major path (initialKey 0))))
  → ⊥
key-not-from-place keyAt rule =
  impossible (trans (rule thirdsThenFourth) (sym (rule octave)))
  where
    impossible : pos 13 ≡ pos 12 → ⊥
    impossible ()

-- Some paths do agree: a fifth and then a fourth is an octave.
fifth-then-fourth
  : tonic (tonicisePath major (4 ∷ 3 ∷ []) (initialKey 60))
    ≡ tonic (tonicisePath major octave (initialKey 60))
fifth-then-fourth = refl

-- An interval reached in two legs: the first leg measured from the tonic, the
-- second from where the first leg ended.
two-legs
  : (scale : Heptatonic) (n m : Integer)
  → intervalSize scale n m + intervalSize scale m 0 ≡ intervalSize scale (n + m) 0
two-legs scale n m =
  trans
    (cong (λ here → (realise scale (n + m) - realise scale m) + (realise scale here - realise scale 0))
      (addInteger-idʳ m))
    (trans (sub-sub (realise scale (n + m)) (realise scale m) (realise scale 0))
      (cong (λ here → realise scale here - realise scale 0) (sym (addInteger-idʳ (n + m)))))

-- Where path dependence comes from.  Tonicising after m steps and again after
-- n more, against tonicising once after n + m: the two key shifts differ by
-- how much bigger the interval n is from the tonic than from step m.  That
-- difference is the failure of the readout to be natural
-- (Tonnetz.Proof.Diatonic.realise-not-natural).
detour
  : (scale : Heptatonic) (n m : Integer)
  → keyShift scale (m ∷ n ∷ []) + intervalSize scale n m
    ≡ keyShift scale (n + m ∷ []) + intervalSize scale n 0
detour scale n m =
  trans
    (cong (_+ fromM)
      (trans (cong (_+ legM) (addInteger-idˡ fromTonic)) (addInteger-comm fromTonic legM)))
    (trans (addInteger-assoc legM fromTonic fromM)
      (trans (addInteger-comm legM (fromTonic + fromM))
        (trans (addInteger-assoc fromTonic fromM legM)
          (trans (addInteger-comm fromTonic (fromM + legM))
            (cong (_+ fromTonic)
              (trans (two-legs scale n m) (sym (addInteger-idˡ (intervalSize scale (n + m) 0)))))))))
  where
    fromTonic = intervalSize scale n 0
    fromM     = intervalSize scale n m
    legM      = intervalSize scale m 0

-- Octaves never cause a detour: any number of octaves shifts the key by that
-- many octaves, in any seven-note scale.
octave-keeps-key
  : (scale : Heptatonic) (octaves : Integer)
  → intervalSize scale (7 * octaves) 0 ≡ 12 * octaves
octave-keeps-key scale octaves =
  trans (cong (_- realise scale 0) (realise-octaves scale octaves 0))
    (add-sub (12 * octaves) (realise scale 0))

-- The names of the notes in a key, renamed by a path: each tonicisation
-- counts every note from the new tonic.
rename : List Integer → Integer → Integer
rename []             name = name
rename (steps ∷ rest) name = rename rest (name - steps)

rename-++
  : (first second : List Integer) (name : Integer)
  → rename (first ++ second) name ≡ rename second (rename first name)
rename-++ []             second name = refl
rename-++ (steps ∷ rest) second name = rename-++ rest second (name - steps)

noteNames : Action paths
noteNames = record
  { Points = Integer
  ; act    = rename
  ; act-ε  = λ _ → refl
  ; act-∙  = λ later earlier name → rename-++ earlier later name
  }

-- Naming a tile after a path is renaming its name along the path.
stepInKey-after
  : (scale : Heptatonic) (path : List Integer) (state : KeyState) (tile : Integer)
  → stepInKey (tonicisePath scale path state) tile ≡ rename path (stepInKey state tile)
stepInKey-after scale []             state tile = refl
stepInKey-after scale (steps ∷ rest) state tile =
  trans (stepInKey-after scale rest (tonicise scale steps state) tile)
    (cong (rename rest) (sub-shift tile steps (anchor state)))

-- The instrument with a key that follows the paths played: a PK-net indexed
-- by paths.  The musical space is the keys with the note names of each, the
-- choice is the key in force, and the lens names each tile in that key.
keyPathNet
  : (scale : Heptatonic)
  → IndexedPKNet
      (historyForm (keyStates scale) Integer)
      (historyContext (keyStates scale) noteNames)
keyPathNet scale =
  historyNet (keyStates scale) (keyStates scale) noteNames
    (λ state → state) (λ _ _ → refl)
    stepInKey (stepInKey-after scale)
