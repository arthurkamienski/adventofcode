# One liner
∩⌟(/×▽) ∩⌟∊ ⊸(⊃(↙¯3|↙3)⍆) °⊚⊛ ⟜◴ ⊜⋕ ⊸≠@\n &fras ⊣&args

# Explanation for future me
# ⊣ &args          # get last arg (input file path)
# ⊜⋕ ⊸≠@\n &fras # read file as string, create mask of not \n, use mask to partition, parse to int
# ⟜◴               # dedup
# °⊚⊛              # sum occurrences (assign index for each value, then count them using unwhere)
# ⊸(⊃(↙¯3|↙3)⍆) # sort counts, get top 3 (reverse) or lowest 3
# ∩⌟∊              # get a mask of the indexes of the top/lowest 3; applies to both the values on top of the stack, sharing the third
# ∩⌟(/×▽)          # apply mask and multiply; applies to both the values on top of the stack, sharing the third
