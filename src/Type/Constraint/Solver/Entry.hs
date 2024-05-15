module Type.Constraint.Solver.Entry
    ( SolvingError(..)
    , Solution
    , solve
    ) where

import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Set as Set

import AST.TypeAnnotation (TypeAnnotation)
import qualified AST.TypeAnnotation as TA
import Parser.Model.Quote (Quote)
import qualified Type.Model as T
import Type.Constraint.Model (Constraint(..), QuotedType(..))
import qualified Type.Constraint.Model as Constraint
import qualified Type.Constraint.Solver.Deduce as Deduce
import Type.Constraint.Solver.Model.Solution (Solution)
import qualified Type.Constraint.Solver.Model.Solution as Solution
import Type.Constraint.Solver.Model.Solver
    ( ReferencesInScope
    , Solver
    , SolvingError(..)
    )
import qualified Type.Constraint.Solver.Model.Solver as Solver
import qualified Type.Constraint.Solver.TypeAnnotation as TypeAnnotation
import qualified Utils.List as List
import qualified Utils.OrderedSet as OrderedSet


solve
    :: ReferencesInScope
    -> T.TypePlaceholder
    -> [Constraint]
    -> Either SolvingError Solution
solve topLevelReferences nextAvailableTypeVariable constraints =
    traverse solveConstraint constraints
        |> Solver.processSolution topLevelReferences nextAvailableTypeVariable


solveConstraint :: Constraint -> Solver ()
solveConstraint constraint =
    case constraint of
        IfThenElse
            { quote, condition, whenTrue, whenFalse, placeholder }
            -> do
            precisedCondition <-
                Constraint.quotedType condition
                    |> deducedSoFar

            solveSimple
                precisedCondition
                T.Bool
                (IfConditionMustBeABool
                    ((Constraint.quote :: QuotedType -> Quote)
                        condition
                    )
                    precisedCondition
                )

            precisedWhenTrue <-
                Constraint.quotedType whenTrue
                    |> deducedSoFar
            precisedWhenFalse <-
                Constraint.quotedType whenFalse
                    |> deducedSoFar
            solveSimple
                precisedWhenTrue
                precisedWhenFalse
                (BothIfAlternativesMustHaveSameType
                    quote
                    precisedWhenTrue
                    precisedWhenFalse
                )

            lastDeduction <-
                Constraint.quotedType whenFalse
                    |> deducedSoFar
            lastDeduction
                |> Solver.updateSolution placeholder


        Application
            { quote
            , functionName
            , functionReference
            , argTypes
            , placeholder
            } -> do
            functionType <-
                buildFunction
                    (NonEmpty.toList argTypes)
                    (T.Placeholder placeholder)
            referenceType <- deducedSoFar functionReference
            solveSimple
                referenceType
                functionType
                (BadApplication
                    quote
                    functionName
                    referenceType
                    functionType
                )


        Function { quote, signatureType, params, body } -> do
            mostPrecisedType <- buildFunction params body
            if TypeAnnotation.isValidInstance (log "signature" signatureType) (log "body" mostPrecisedType) then
                return ()
            else
                Solver.fail (const <| TODO "Function - HERE")
            -- let generalizedAnnotation = fromTypeAnnotation signatureType

            -- (instantiationPlaceholders, precised) <-
            --     buildFunction params body
            --         |> Solver.recordingGeneratedPlaceholder

            -- generalizedBody <-
            --     Generalize.fromDefinition instantiationPlaceholders precised

            -- solveGeneric
            --     generalizedAnnotation
            --     generalizedBody
            --     (\_ -> TODO ("Function Solver :\n" <> show generalizedAnnotation <> "\n" <> show generalizedBody))



            -- instancedSignature <- Instantiate.fromTypeAnnotation signatureType

            -- solveSimple
            --     instancedSignature
            --     definition
            --     (FunctionDefinitionMustMatchType quote signatureType definition)


--         TopLevelDefinition { reference, typeAnnotation, placeholder } -> do
--             type_ <- TypeAnnotation.toType typeAnnotation
--             Solver.updateSolution placeholder type_


        LetDefinition { reference, type_, placeholder, generated } -> do
            -- (instantiationPlaceholders, precised) <-
            --     deducedSoFar type_
            --         |> Solver.recordingGeneratedPlaceholder
            -- let expressionPlaceholders =
            --         Set.union instantiationPlaceholders generated
            -- genericType <-
            --     Generalize.fromDefinition expressionPlaceholders precised
            -- Solution.Generic reference genericType
            --     |> Solver.updateSolution placeholder
            TODO "LetDefinition"
                |> const
                |> Solver.fail


deducedSoFar :: T.Type -> Solver T.Type
deducedSoFar =
    Deduce.mostPrecised


buildFunction :: [T.Type] -> T.Type -> Solver T.Type
buildFunction params finalType =
    List.foldl
        (\builtType param -> T.Function param builtType)
        finalType
        (List.reverse params)
        |> deducedSoFar


solveSimple :: T.Type -> T.Type -> (Solution -> SolvingError) -> Solver ()
solveSimple a b error = do
    precisedA <- Deduce.mostPrecised a
    precisedB <- Deduce.mostPrecised b

    case (precisedA, precisedB) of
        (T.Function argA returnA, T.Function argB returnB) -> do
            precisedArgA <- Deduce.mostPrecised argA
            precisedArgB <- Deduce.mostPrecised argB

            solveSimple precisedArgA precisedArgB error
            solveSimple returnA returnB error


        (T.Custom _ argsA, T.Custom _ argsB) -> do
            List.zip (OrderedSet.toList argsA) (OrderedSet.toList argsB)
                |> traverse (\(argA, argB) -> solveSimple argA argB error)
                |> void


        (T.Placeholder pA, T.Placeholder pB) -> do
            if pA == pB then
                return ()
            else do
                nextPlaceholder <- Solver.nextPlaceholder
                Solver.updateSolution pA nextPlaceholder
                Solver.updateSolution pB nextPlaceholder
                return ()


        (T.Placeholder pA, _) -> do
            Solver.updateSolution pA b


        (_, T.Placeholder pB) -> do
            Solver.updateSolution pB a


        _ ->
            if precisedA == precisedB then
                return ()
            else
                Solver.fail error


-- solveGeneric
--     :: GenericType -> GenericType -> (Solution -> SolvingError) -> Solver ()
-- solveGeneric a b error = do
--     case (a, b) of
--         (G.Function argA returnA, G.Function argB returnB) -> do
--             trace "hey" (return ())
--             solveGeneric argA argB error
--             trace "ho" (return ())
--             solveGeneric returnA returnB error
-- 
--         (G.Variable idA, G.ParentVariable idB placeholder) -> do
--             if idA == idB then
--                 return () -- TODO Should update solution
--             else
--                 Solver.fail error
--                     |> trace (show a <> " vs " <> show b)
-- 
-- 
-- 
--         (G.Custom _ argsA, G.Custom _ argsB) -> do
--             List.zip argsA argsB
--                 |> traverse (\(argA, argB) -> solveGeneric argA argB error)
--                 |> void
-- 
-- 
--         (G.Placeholder pA, G.Placeholder pB) -> do
--             if pA == pB then
--                 return ()
--             else do
--                 p <- Solver.nextPlaceholder
--                 Solver.updateSolution pA (Solution.Instanced p)
--                 Solver.updateSolution pB (Solution.Instanced p)
--                 return ()
-- 
-- 
--         -- (I.Placeholder pA, _) -> do
--         --     Solver.updateSolution pA (Solution.Instanced b)
-- 
-- 
--         -- (_, I.Placeholder pB) -> do
--         --     Solver.updateSolution pB (Solution.Instanced a)
-- 
-- 
--         _ ->
--             if a == b then
--                 return ()
--             else
--                 Solver.fail error
--                     |> trace (show a <> " vs " <> show b)
