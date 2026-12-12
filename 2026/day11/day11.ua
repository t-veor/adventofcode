┌─╴DR
  ~ {Ranges Density}
  Empty ← New [¯∞_∞] [0]
  All   ← New [¯∞_∞] [1]

  F ↚ (
    ⍥⋅Empty =0⧻⊸Ranges
  
    ≠¯∞ ⊢⊢⊸Ranges
    ⍥(⍜Density(⊂0) ⍜Ranges(⊂[¯∞ ⊢] ⊸⊢))
  
    ≠∞ ⊣⊣⊸Ranges
    ⍥(⍜Density(˜⊂0) ⍜Ranges(˜⊂[⊙∞ ⊣] ⊸⊣))
  
    # ⍜Ranges⍆
  )

  Fix ↚ (
    F
    ⍜°New(∩⌞▽ ⊸≡/≠)
    ⍜°New(
      \+⊂1⧈≠ ◡⋅∘
      ⊓⌞⊜⊃[⊢⊢|⊣⊣]⊜⊢
    )
    F
  )

  New ← ⌅(Fix) New

  Offset ← ⍜⊙Ranges+ ⊙Fix
  Invert ← (
    ⍜Density⇌
    ⍜Ranges(⍆ +1 ¯ ≡⇌ ⇌)
  )

  Lookup ← ⊏ ⊣⊚ ≤ ⊙(≡⊢ °New)

  Sample   ↚ ≡⌟Lookup
  Assemble ↚ Fix New ˜≡⊂⊸⬚∞↻₁

  Split ← (
    /+⊸≤ ⟜(⟜Sample ◴⍆ ⊂ ⊙(♭ ⊸Ranges))
    ⊃(⊙⍜⊣⋅0 ∩⌞↙|∩⌞(↘-1))
    ∩Assemble
  )

  Merge ← Assemble ⟜(+ ∩⌞Sample) ◴⍆♭⊂ ◡∩Ranges
└─╴

EvalCond ← ⍣(
  <⋕°$"acc < _"
| >⋕°$"acc > _")

EvalOp ← ⍣(
  + ⋕°$"acc = acc + _"
| ˜- ⋕°$"acc = _ - acc")

EvalOne ← ⍣(
  °$"_ if _"
  ˜⊙∘ ⊸⊙EvalCond
  ⨬(◌|EvalOp)
| EvalOp)

RangeCond ← ⍣(
  DR.Split ⋕°$"acc < _"
| ˜⊙∘ DR.Split +1 ⋕°$"acc > _")

RangeOp ← ⍣(
  DR.Offset ⋕°$"acc = acc + _"
| DR.Invert DR.Offset ¯ ⋕°$"acc = _ - acc")

RangeOne ← ⍣(
  °$"_ if _"
  DR.Merge RangeOp ⊙RangeCond
| RangeOp)

Star₁ ← ∧EvalOne ⊙2026
Star₂ ← DR.Lookup 2026 ∧RangeOne ⊙DR.All

&fras ⍣(◇⊏1)"input.txt" &args
⊜□⊸≠@\n
⟜Star₁
Star₂
