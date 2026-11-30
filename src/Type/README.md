# Goal
Type checking the given code.

# How

Input : AST.Module

## Custom Type
1. Make sure they have all constructor generic variable declared

## Type Alias
1. Make sure Type Alias have all generic variable declared

## Data
1. Use the definition of types, constructors and functions as a valid context
1. For each top-level function, one by one :
    1. Eliminate scope consideration
    1. Gather constraints, which are requirements that types must follow to have valid types
    1. Make sure there is a type solution that solves the constraint system
        * Input : Constraints
        * Instantiate type variable/unbounded everytime
            - Assign a placeholder to type variable
            - Top-level params, application (data or constructor), other ?
        * Make sure function generic params are unbounded for type signature
        * Generalize in `updateSolution`

Output : Either SolvingError Solution

# TODO
* Closure variable (from parent scope)
* Generic instantiation
