module Type.Constraint.Solver.TypeAnnotation
    ( toType
    , doesTypeMatch
    ) where

import Control.Monad.State (State)
import qualified Control.Monad.State as State
import qualified Data.Map as Map
import qualified Data.Set as Set

import AST.Identifier (TypeVariableId)
import AST.TypeAnnotation (TypeAnnotation)
import qualified AST.TypeAnnotation as TA
import qualified Type.Constraint.Solver.Deduce as Deduce
import Type.Constraint.Solver.Model.Solver (Solver)
import qualified Type.Constraint.Solver.Model.Solver as Solver
import Type.Model (Type(..), TypePlaceholder)
import qualified Type.Model as Type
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


---


doesTypeMatch :: TypeAnnotation -> Type -> Bool
doesTypeMatch signature type_ =
    recursiveDoesTypeMatch signature type_
        |> flip State.evalState initialContext


type Context = Map TypeVariableId Type

initialContext :: Context
initialContext =
    Map.empty
    

recursiveDoesTypeMatch :: TypeAnnotation -> Type -> State Context Bool
recursiveDoesTypeMatch signature type_ =
    case (pipeTrace "signature " signature) of
        TA.Variable id -> do
            context <- State.get
            case Map.lookup id context of
                Just previousType ->
                    Type.canMatch previousType type_
                        |> return

                Nothing -> do
                    State.modify (Map.insert id type_)
                    return True

        TA.Bool ->
            return <| type_ == Bool

        TA.Int ->
            return <| type_ == Int

        TA.Float ->
            return <| type_ == Float

        TA.Char ->
            return <| type_ == Char

        TA.String ->
            return <| type_ == String

        TA.Function { arg = argAnnotation, returnType = returnAnnotation } ->
            case type_ of
                Function { arg = argType, returnType } -> do
                    sameArgs <- recursiveDoesTypeMatch argAnnotation argType
                    sameReturn <-
                        recursiveDoesTypeMatch returnAnnotation returnType
                    return (pipeTrace "sameArgs" sameArgs && pipeTrace "sameReturn" sameReturn)

                _ ->
                    return <| False

        TA.Custom { typeName = typeNameAnnotation, args = argsAnnotations } ->
            case type_ of
                Custom typeName args -> do
                    doArgsMatch <-
                        OrderedSet.toList args
                            |> List.zip argsAnnotations
                            |> traverse (\(a, t) -> recursiveDoesTypeMatch a t)
                            |> map (List.all identity)

                    typeNameAnnotation == typeName
                        && doArgsMatch
                        |> pipeTrace "CUstom"
                        |> return

                _ ->
                    return <| False
