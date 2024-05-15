# Goal
Gather, in order, the constraints we'll use to understand the type of each expression
* Use Instance and Application constraint to defer look up in context
* Link every constraint with placeholders
* Generalized Let Definitions will be added to context later

# How

Input : AST.Module

Output : Either ConstraintError [Constraint]
