module Type.Constraint.Solver.Model.Solver
    ( ReferencesInScope
    , Solver
    , SolvingError(..)
    , deducedSoFar
    , fail
    , nextPlaceholder
    -- , nextVariable
    , processSolution
    -- , recordingGeneratedPlaceholder
    , updateSolution
    ) where

-- import Control.Monad.State (StateT)
-- import qualified Control.Monad.State as State
import Control.Monad.Trans.RWS.CPS (RWST)
import qualified Control.Monad.Trans.RWS.CPS as RWST
import qualified Data.Map as Map
import qualified Data.Set as Set

import AST.Identifier (ReferenceId, TypeVariableId)
import qualified AST.Identifier as Identifier
import AST.TypeAnnotation (TypeAnnotation)
import Parser.Model.Quote (Quote)
import Type.Constraint.Reference (Reference)
import Type.Constraint.Solver.Model.Solution (Solution)
import Type.Model (Type)
import qualified Type.Model as T
import qualified Utils.List as List
import qualified Utils.Tuple as Tuple


type Solver a =
    RWST
        ReferencesInScope
        ()
        State
        (Either SolvingError)
        a


type ReferencesInScope =
    Map Reference TypeAnnotation


data State =
    State
        { solution :: Solution
        , nextTypePlaceholder :: T.TypePlaceholder
        }


data SolvingError
    = TypeVariableCannotSatisfyBothConstraint Type Type Solution
    | IfConditionMustBeABool
        { quote :: Quote
        , type_ :: Type
        , solutionSoFar :: Solution
        }
    | BothIfAlternativesMustHaveSameType
        { quote :: Quote
        , whenTrue :: Type
        , whenFalse :: Type
        , solutionSoFar :: Solution
        }
    | BadApplication
        { quote :: Quote
        , functionName :: ReferenceId
        , referenceType :: Type
        , functionType :: Type
        , solutionSoFar :: Solution
        }
    | FunctionDefinitionMustMatchType
        { quote :: Quote
        , signatureType :: TypeAnnotation
        , definitionType :: Type
        , solutionSoFar :: Solution
        }
    | TODO String
    | ShouldNotHappen
        { msg :: String
        , solutionSoFar :: Solution
        }
    deriving (Eq, Show)


initialState :: T.TypePlaceholder -> State
initialState nextAvailablePlaceholder =
    State
        { solution = Map.empty
        , nextTypePlaceholder = nextAvailablePlaceholder
        }


deducedSoFar :: Solver Solution
deducedSoFar =
    RWST.get
        |> map solution


fail :: (Solution -> SolvingError) -> Solver a
fail e = do
    solution <- deducedSoFar
    lift <| Left (e solution)


nextPlaceholder :: Solver Type
nextPlaceholder = do
    state <- RWST.get
    let (T.TypePlaceholder next) = nextTypePlaceholder state
    RWST.put <| state { nextTypePlaceholder = T.TypePlaceholder <| next + 1 }
    next
        |> T.TypePlaceholder
        |> T.Placeholder
        |> return


-- recordingGeneratedPlaceholder :: Solver a -> Solver (Set T.TypePlaceholder, a)
-- recordingGeneratedPlaceholder solver =
--     let
--         readNextPlaceholderNumber = do
--             state <- State.get
--             let (T.TypePlaceholder placeholderNumber) =
--                     nextPlaceholder state
--             return placeholderNumber
--     in do
--     fromPlaceholder <- readNextPlaceholderNumber
--     result <- solver
--     nextPlaceholderAfter <- readNextPlaceholderNumber
-- 
--     let generated =
--             List.range fromPlaceholder nextPlaceholderAfter
--                 |> map T.TypePlaceholder
--                 |> Set.fromList
--     return (generated, result)


-- nextVariable :: Solver TypeVariableId
-- nextVariable = do
--     state <- State.get
--     let next = nextTypeVariable state
--     State.put <| state { nextTypeVariable = next + 1 }
--     Identifier.generateTypeVariableId next
--         |> return


updateSolution :: T.TypePlaceholder -> Type -> Solver ()
updateSolution placeholder concludedType = do
    typeSolution <- RWST.gets solution

    case Map.lookup placeholder typeSolution of
        Nothing ->
            addToSolution placeholder concludedType

        Just currentSolution ->
            if T.canMatch currentSolution concludedType then
                return ()
            else
                TypeVariableCannotSatisfyBothConstraint
                    currentSolution
                    concludedType
                    |> fail


addToSolution :: T.TypePlaceholder -> Type -> Solver ()
addToSolution placeholder t =
    RWST.modify
        (\state ->
            solution state
                |> Map.insert placeholder t
                |> (\newSolution -> state { solution = newSolution })
        )


processSolution
    :: ReferencesInScope
    -> T.TypePlaceholder
    -> Solver a
    -> Either SolvingError Solution
processSolution context nextAvailablePlaceholder solver =
    RWST.execRWST solver context (initialState nextAvailablePlaceholder)
        |> map Tuple.first
        |> map solution
