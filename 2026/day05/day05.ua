# Experimental!
IsNum  ← "\\[\\d+\\]"
IsMult ← "\\[\\*\\d+\\]"
IsDiv  ← "\\[/\\d+\\]"
IsSub  ← "\\[\\d+->\\d+\\]"
IsOct  ← "\\[oct\\]"
IsBksp ← "\\[bksp\\]"

AppendNum ← ˜(+ × 10) ⋕ ↘1 ↘¯1
MultNum   ← × ⋕ ↘2 ↘¯1
DivNum    ← ⌊÷ ⋕ ↘2 ↘¯1
SubNums ← (
  ∩°□ ⊃(⊢|⊣) ⊙$"_" ♭ regex "\\d+"
  ⊙⊃⋅∘∘
  ⊸⦷
  ⍜⊜□(↯△⊙□)
  ⋕
)
Oct  ← /+ × ≡˜ⁿ10 ⇡ ⊸⧻ ⍢(⊃(⌊÷8|◿8)|>0) ◌
Bksp ← ⌊÷10 ◌

SelectFunction ← ⊢ ⊚ ≡(≡(⧻ regex)) {IsNum IsMult IsDiv IsSub IsOct IsBksp}
ApplyFunction  ← +∩× ⊃⊸≤> 9999 ⊸⨬(AppendNum|MultNum|DivNum|SubNums|Oct|Bksp) ⊙°□ ⊸SelectFunction

It ← ⟜(
  ⊃(◴ ♭ ⊞ApplyFunction|⊂◌|⊂□⋅∘⋅∘)
  ▽◡(¬˜∊)
)

Input ← (
  &fras "./input.txt"
  ⊸≠@ 
  ⊜□
)

[]
[]
[0]
Input
⍢(It|>0 ⧻ ◌)
⋅◌
⊃(/+°□⋅(⊡¯5)|/+)
