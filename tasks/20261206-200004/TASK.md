# Iterative Clone and Eq

- STATUS: OPEN
- PRIORITY: 40
- TAGS:

Parse, print, drop and bin_prot write are iterative; derived Clone, PartialEq,
Ord and Hash still recurse and overflow the stack on parser output nested a
few hundred thousand deep.
