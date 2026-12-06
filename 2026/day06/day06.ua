# Coord₁ ← 11_20
# Coord₂ ← 10_22
# Coord₃ ← 12_20
# Want   ← 7

Coord₁ ← 47_30
Coord₂ ← 29_59
Coord₃ ← 56_35
Want   ← 2026

# Map ?
Parse ← (
  /◇⊂ ⊜(
    □ ≡⊟ ∩⋕ ⊙°/$"_,_" °$"_-_"
  )⊸≠@\n

  °⊟⍉ ⍆ ⊂⊸≡⇌
  ⊕□
)

# CornerIdxs ? Map
Corners ← ⊚=2 ≡◇⧻

# Dists ? StartIdxs Map
BFSDist ← (
  ⊙⊃(˜↯∞ ⧻|0|∘) # Frontier Dists CurrDist Map ?

  ⋅⊙⋅◌ ⍢(
    # Frontier Dists CurrDist Map ?

    # Set Dists[Frontier] = CurrDist
    ⟜⊸⍜⊏◌
    # Increment CurrDist
    ⊙⊙+₁

    ⊸₃(
      ⊃⊙⋅⋅∘⋅∘ # Frontier Map Dists ?
      ◴⍆ /◇⊂⊏ # NextFrontier ? Frontier Map
      # Keep only elems for which Dist[NextFrontier] = inf
      ▽=∞ ⤚⊏
    )
  | >0⧻)
)

# ? Map
Star₁ ← (
  BFSDist ⊸Corners
  ⊢ ▽=⊸/↥ ∩⌞▽⊸≠∞ °˜⊏
)

# CornerIdxs ? Map
AdjCorners ← ↙2 ⊏⍏⤚⊏ ⟜(BFSDist ¤⊢) ⊸Corners

# Grid ? Map
RecoverGrid ← (
  ⊃(√/+>0≡◇⧻     # Compute side length
  | ⊸AdjCorners  # Find a pair of adjacent corners
    ≡⌟(BFSDist¤) # Compute distances from each corner
    ⍏ ⍉⊟ ⊃/+⊢    # Rank indices by (distA + distB, distA)
  )
  ↯˙⊟ # Reshape indices into NxN grid
)

# Grid ? Grid
RecoverOrientation ← (
  # Generate all possible rotations + flips
  ♭₂⇡2_4
  ≡⌟(⊙(⍥⍉|⍥(⇌⍉)) °⊟)
  # Check which orientation has the right delta
  ⊸≡(-∩⌟(⊢⊚=)1 2)
  ≡⌞≍ -Coord₁ Coord₂
  ⊢▽
)

# ? Map
Star₂ ← (
  RecoverGrid
  RecoverOrientation

  + ˜-Coord₃ ∩⌟(⊢⊚=)3 Want
  /$"_,_"
)

&fras ⍣(◇⊏1|"input.txt") &args
Parse
&p ⊸Star₁
&p Star₂
