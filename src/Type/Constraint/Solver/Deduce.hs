module Type.Constraint.Solver.Deduce
    ( mostPrecised
    ) where

import qualified Data.Map as Map

import Type.Constraint.Solver.Model.Solver (Solver)
import qualified Type.Constraint.Solver.Model.Solver as Solver
import qualified Type.Constraint.Solver.Model.Solution as Solution
import Type.Model (Type(..))
import qualified Utils.Maybe as Maybe
import qualified Utils.OrderedSet as OrderedSet


mostPrecised :: Type -> Solver Type
mostPrecised type_ =
    case type_ of
        Placeholder p -> do
            solution <- Solver.deducedSoFar
            Map.lookup p solution
                |> Maybe.withDefault type_
                |> return

        Custom typeId args -> do
            precisedArgs <-
                args
                    |> OrderedSet.toList
                    |> traverse mostPrecised
                    |> map OrderedSet.fromList
            Custom typeId precisedArgs
                |> return


        Function arg returnType -> do
            precisedArg <- mostPrecised arg
            precisedReturnType <- mostPrecised returnType
            Function precisedArg precisedReturnType
                |> return


        _ ->
            return type_
