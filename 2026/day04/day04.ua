MinInstr ← (
  ⊸≠@?
  ⊙°⊏
  ∩⌞▽

  # exploiting behavior of antisel -- only works if duplicate select indices all have the same element
  ⍢(+1|⍣(⋅0 ⬚@.⌝⊏)1 ◿) 1
  ⊙⋅◌
)

Star₁ ← /+ ⊜MinInstr⊸≠@\n
Star₂ ← MinInstr ▽⊸≠@\n

&fras ⍣(◇⊏1|"input.txt") &args
⟜Star₁
Star₂
