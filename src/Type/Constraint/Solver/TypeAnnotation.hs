module Type.Constraint.Solver.TypeAnnotation
    ( toType
    ) where

import qualified Data.Map as Map
import qualified Data.Set as Set

import AST.Identifier (TypeVariableId)
import AST.TypeAnnotation (TypeAnnotation)
import qualified AST.TypeAnnotation as TA
import qualified Type.Constraint.Solver.Deduce as Deduce
import Type.Constraint.Solver.Model.Solver (Solver)
import qualified Type.Constraint.Solver.Model.Solver as Solver
import Type.Model (Type(..), TypePlaceholder)
import qualified Utils.List as List
import qualified Utils.OrderedSet as OrderedSet
import qualified Utils.Tuple as Tuple


type VariableContext =
    Map TypeVariableId Type


toType :: TypeAnnotation -> Solver Type
toType annotation =
    toTypeWithContext Map.empty annotation
        |> map Tuple.second

toTypeWithContext
    :: VariableContext
    -> TypeAnnotation
    -> Solver (VariableContext, Type)
toTypeWithContext mapping annotation =
    case annotation of
        TA.Bool ->
            return (mapping, Bool)

        TA.Int ->
            return (mapping, Int)

        TA.Float ->
            return (mapping, Float)

        TA.Char ->
            return (mapping, Char)

        TA.String ->
            return (mapping, String)

        TA.Function { arg = argAnnotation, returnType = returnAnnotation } ->
            do
                (mapping1, argType) <- toTypeWithContext mapping argAnnotation
                (mapping2, returnType) <-
                    toTypeWithContext mapping1 returnAnnotation

                (mapping2, Function argType returnType)
                    |> return

        TA.Custom { typeName, args = argsAnnotations } -> do
            args <- traverse toType argsAnnotations
            (mapping, Custom typeName <| OrderedSet.fromList args)
                |> return

        TA.Variable id ->
            case Map.lookup id mapping of
                Just assignedPlaceholder ->
                    (mapping, assignedPlaceholder)
                        |> return

                Nothing -> do
                    newPlaceholder <- Solver.nextPlaceholder
                    let newMapping = Map.insert id newPlaceholder mapping
                    (newMapping, newPlaceholder)
                        |> return
