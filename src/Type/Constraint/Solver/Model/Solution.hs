module Type.Constraint.Solver.Model.Solution
    ( Solution
    ) where

import Type.Model (Type, TypePlaceholder)


type Solution
    = Map TypePlaceholder Type
