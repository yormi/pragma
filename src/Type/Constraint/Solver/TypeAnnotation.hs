module Type.Constraint.Solver.TypeAnnotation
    ( toType
    , isValidInstance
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
import qualified Type.Model as T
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


isValidInstance :: TypeAnnotation -> Type -> Bool
isValidInstance signature type_ =
    recursiveIsValidInstance signature type_
        |> flip State.evalState initialContext


type Context = Map TypeVariableId Type

initialContext :: Context
initialContext =
    Map.empty
    

recursiveIsValidInstance :: TypeAnnotation -> Type -> State Context Bool
recursiveIsValidInstance signature type_ =
    case (signature, type_) of
        (TA.Variable id, T.Placeholder placeholder) -> do
            context <- State.get
            case Map.lookup id context of
                Just previousType ->
                    T.canMatch previousType type_
                        |> return

                Nothing -> do
                    State.modify (Map.insert id type_)
                    return True

        (_, T.Placeholder placeholder) ->
            return True

        (TA.Bool, T.Bool) ->
            return True

        (TA.Int, T.Int) ->
            return True

        (TA.Float, T.Float) ->
            return True

        (TA.Char, T.Char) ->
            return True

        (TA.String, T.String) ->
            return True

        (TA.Function argAnnotation returnAnnotation
            , T.Function argType returnType) -> do
            sameArgs <- recursiveIsValidInstance argAnnotation argType
            sameReturn <- recursiveIsValidInstance returnAnnotation returnType
            return (sameArgs && sameReturn)

        (TA.Custom idAnnotation argsAnnotation, T.Custom idType argsType) -> do
            doArgsMatch <-
                OrderedSet.toList argsType
                    |> List.zip argsAnnotation
                    |> traverse (\(a, t) -> recursiveIsValidInstance a t)
                    |> map (List.all identity)

            idAnnotation == idType
                && doArgsMatch
                |> return

        _ ->
            return False
