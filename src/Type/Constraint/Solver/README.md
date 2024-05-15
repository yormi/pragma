# Goal
Solve constraint system by figuring out the type of every placeholder. Raise an error if a placeholder needs 2 types to solve system.

# How

Input : [Constraint]

For Data only
* Use scope for every named data
* Instantiate type variable/unbounded everytime
    - Assign a placeholder to type variable
    - Top-level params, application (data or constructor), other ?
* Make sure function generic params are unbounded for type signature
* Generalize in `updateSolution`

Output : Either SolvingError Solution
