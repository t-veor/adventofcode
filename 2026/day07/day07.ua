ParseAt ← (
  °$"_ is at _,_"
  ⊃(□¤˜⊗□ ⊙⋅◌|□¤1|⊟∩⋕ ◌)
)
ParseFrom ← (
  °$"_ is _,_ from _"
  ⊃(□⊟∩⌟(˜⊗□) ⊙⋅◌|□1_¯1|⊟∩⋕ ◌)
)
ParseBetween ← (
  °$"_ is between _ and _"
  ⊃(□⊟₃∩₃⌟(˜⊗□)
  | □1_¯0.5_¯0.5
  | 0_0)
)

Parse ← (
  ⟜(◴⍆ ⊜□°×)
  ⊜□⊸≠@\n
  ⊸≡⌟⍣(ParseAt|ParseFrom|ParseBetween)
  ∩⌞≡⊂ ⊓(⬚0≡◇⬚0⌝⊏|°⊟⍉)
)

Eps ← 1e¯12
GaussJordanElim ← ⍥(
  ⍜°⊂⍣(
    ⊢⊚>Eps⊸⌵
    ⍩(-⊸₂(⊞×⧋⊏) ⊙˜⊙∘ ⟜(÷⊸⊏))
  )˜⊙∘
) ⊸⧻

GetCoords ← (
  ⊃(˜⊗□ ⊙⋅◌|⋅⊙∘)
  ∩⌞(⊣⊏ ⊢⊚<Eps⌵-1 ⊸⧋⊏)
  $"_,_"
)

&fras ⍣(◇⊏1|"input.txt") &args
Parse
∩GaussJordanElim

◡(&p GetCoords "SHOVEL")
&p GetCoords "X"
