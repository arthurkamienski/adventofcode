Parse ← ≡⊟ ⊃(⋕⊢|⊜⋕⊸≠@,°□⊣) ⊜□ ⊸≠@-

It ← ⟜(
  ⊚≡(>0 /+∊ °□) ⊙¤
  ⊸(▽⤚(¬˜∊))
  ⊃(∘|◴⊂)
)

DropIndexes ← ▽⊃(¬∊⊙(⇡⧻)|⋅∘)

# TopBorder ← get ⊙⋅∘ ⊙¤ ⊢

# TopBorder ← (
#   ⊃(⊂|⊢▽⊸(¬∊) ⊙(°□ ⊸get)|+ 0_1 ⊸get ⋅⊙⋅∘)
#   ⊃(⊙⊙∘|insert ⋅⊙⋅∘∘)
# )

GetCandidateBorders ← °□get⊙⋅◌
KeepBorders         ← ▽⊸∊
DropVisited         ← ▽⊸(¬∊)
GetNext ← (
  ⊃(⋅⊙∘|GetCandidateBorders)
  ⊙KeepBorders
  DropVisited
  ⊢
)
GetCoord      ← get ⊙⋅⋅⋅
UpdateVisited ← ⊂
TopBorder ← (
  ⊃(GetNext|UpdateVisited|+ 0_1 GetCoord|⋅⋅⊙⊙∘)
  ⊃(⊙⊙⋅⊙∘|insert ⊙⋅⊙⋅⋅∘)
)

&fras "./test2.txt"
⊸≠@\n
⊜(□Parse)
/◇⊂
⊸≡⇌
⊂
◴
≡(⊃⊢⊣)
⊕□
(⊃(⇡⊸⧻|˜↯ ¯1_¯1 ⧻))
∩⌞map
⊃(⊢⊚≡(=2⧻°□)|˜▽°map≡(<4⧻°□)|∘)
⊃(⊙⊙∘|insert ⊙0_0 ⊙⋅⋅∘)
⊙[]
TopBorder
TopBorder
TopBorder
TopBorder
TopBorder
# TopBorder
# ⊙⊙(˜map∩⌞▽ ⊸≡(<4⧻°□) ⊃⋅∘∘ °map)
# ⊙¤

# ⊙⊙(°map⊸≡(<4⧻°□))
# TopBorder

# ⟜(
#   ⊢⊚≡(=2⧻°□)
#   0_0
#   ⊃⋅∘∘
#   ⟜insert
# )
# ⊃⋅∘∘
# ⊃(DropIndexes|°□⊡)

# ⊃(⊙∘|⋅(
#     ⟜(insert ⊙0_1 ⊢)
#     (insert ⊙1_0 ⊣)
#   ))
# ⊙¤
# ⤚≡(/+∊°□)
# =1
# ⊚
# ¤
# ˜⍚(/+∊)
# ⊙¤
# ˜≡∊
# ⊃(⊙∘
# | °□⊡
# )
#   ⊂
# )

# ⟜(∩¤ ⟜(˜⊟ □0_0) ⊢⊚≡(=2⧻°□))

# ⟜(⊚≡(×⊃(<4|>0)⧻°□))
# ⊙⊸∘
# ⍢(It|>1 ⧻ ⊙◌◌)
# ⊢⊙◌◌
