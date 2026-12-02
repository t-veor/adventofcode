Colors ← "roygbv"

ClockRem ← +×⟜(⊸=0◿)

Parse    ← ▽⊸<⧻Colors ⊗Colors
Distance ← /+ ClockRem ⧻Colors °\+
Reorder  ← ⊏⍖ ⊸ClockRem ⧻Colors

Star₁ ← Distance
Star₂ ← Distance Reorder

&fras ⍣(◇⊏1|"input.txt") &args
Parse
⟜Star₁
Star₂
