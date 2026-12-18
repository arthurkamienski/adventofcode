# Experimental!
# experimental to use 'above' and keep parts in correct order

TestProgram₁ ← "obbvb"
TestProgram₂ ← "roygbv"
TestProgram₃ ← "vbgyor"
TestProgram₄ ← "vvvvvv"
TestProgram₅ ← "rybryb"
TestProgram₆ ← "rvvvbg"
TestProgram₇ ← "groovyyoyo"
TestProgram₈ ← "roygbvroygbvroygbv"

∩(/+ +1 ◿⧻ ⟜(-1 ⧈- ⊂0 ⊗)) ◠⟜(⊏⍏ ⊸⊗ ⇌↻1) "roygbv" &fras ⊣ &args

# &fras ⊣ &args # input program
# "roygbv"      # color order
# ◠(⟜(
#     (⇌↻1) # sort order by distance
#     ⊸⊗    # get indexes of order in the input program
#     ⊏⍏    # sort input program according to order
#   )
# ) # sort program by reverse order
# ∩(
#   ⟜(⧈- ⊂0 ⊗)   # calculate distance between steps
#   +1 ◿ ⧻ ⊙(-1) # wrap around if needed using mod
#   /+           # sum steps
# )              # count steps
