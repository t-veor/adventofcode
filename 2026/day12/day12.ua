# Takes full advantage of the fact that in both the mundane and recursive
# versions of the rooms, only the middle of every single edge is connected and
# relevant.
# A general solution is likely not possible.

~Room {Recursive Mundane}

┌─╴Dir ~ Delta Down Flip Left Right Up
  |Right |Down |Left |Up

  Flip  ← ⍜÷₂⍜⌊¬ $_
  Delta ← ˜⊏A₂
└─╴

Parse ← (
  °/$"_\n\n\n_"
  map ≡◇(⊓(⊏6|Room ∩(⊜∘⊸≠@\n)) °□₃ °/$"_\n\n_")
)

Centers ← ⧋+ ⊸⧋×A₂ ÷2-1△

# ? Mundane
MundaneDists ← (
  ⟜∘ ⊸Centers
  ≡⌟₂(
    ¤
    ≡⌟(◌path(˜↯1⊸⧻ ▽≠@#⤚⬚@#⊡ ⧋+A₂ ⊙◌|≍))
  )
)

# ? Recursive DistMap
RecursiveDists ← (
  ⟜∘ ≡˜⊂ °⊏ ⊸Centers
  ≡⌟₃(
    ¤
    ≡⌟₂(◌path(
        ⊙◌
        # Try walking one step onto an adjacent cell
        ⊃(⍜°˜⊂⌟⊃Flip(+Delta)
          # and also try walking to all the directions in the current cell
        | ⊙≡⌟˜⊂ °˜⊏ ⊏ ⊙⤚(⬚(↯4_4 ∞)get ⬚@\0⊡) °˜⊂⌟
        )
        ⊓(⊂1|⊂) ˜⊙∘
      | ≍)
    )
  )
)

&fras ⍣(◇⊏1)"input.txt" &args
Parse
⟜≡(MundaneDists Room.Mundane)
# This takes a little while...
⍥₈⟜≡⌟(RecursiveDists Room.Recursive)
RecursiveDists Room.Recursive get@T
/↧ ↘1 ⊢
