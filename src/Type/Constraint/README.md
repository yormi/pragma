# Goal
Type checking the given code.

# How

Input : AST.Module

1. Make sure Custom Type have all constructor generic variable declared
1. Use the definition of types, constructors and functions as a valid context
1. For each function, one by one :
    1. Gather constraints, which are requirements that types must follow to have valid types
    1. Make sure there is a type solution that solves the constraint system

Output : Either SolvingError Solution
