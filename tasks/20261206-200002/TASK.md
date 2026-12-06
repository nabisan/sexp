# Allocation in record conversion

- STATUS: OPEN
- PRIORITY: 60
- TAGS:

Derived of_sexp is 187 ns/record and sexp_of 787 ns/record on M4, vs 134 and
589 for the reference. Both are malloc bound: every atom and every field pair
is its own Vec. Measure an atom representation that borrows static names and
small inline atoms before changing the public enum.
