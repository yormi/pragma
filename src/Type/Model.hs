module Type.Model
    ( Kind(..)
    , Type(..)
    , TypePlaceholder(..)
    , canMatch
    ) where

import AST.Identifier (TypeId, TypeVariableId)
import Utils.OrderedSet (OrderedSet)
import qualified Utils.OrderedSet as OrderedSet
import qualified Utils.List as List


data Kind
    = Kind
        { typeVariables :: OrderedSet TypeVariableId
        , typeId :: TypeId
        }
    deriving (Eq, Show)


data Type
    = Bool
    | Int
    | Float
    | Char
    | String
    | Function
        { arg :: Type
        , returnType :: Type
        }
    | Unbound
        { name :: TypeVariableId
        , placeholder :: TypePlaceholder
        }
    | Placeholder TypePlaceholder
    | Custom TypeId (OrderedSet Type)
    deriving (Eq, Show)


newtype TypePlaceholder
    = TypePlaceholder Int
    deriving (Eq, Ord, Show)


canMatch :: Type -> Type -> Bool
canMatch a b =
    case (a, b) of
        (Placeholder pA, _) ->
            True

        (_, Placeholder pA) ->
            True

        (Bool, _) ->
            a == b

        (Int, _) ->
            a == b

        (Float, _) ->
            a == b

        (Char, _) ->
            a == b

        (String, _) ->
            a == b

        (Function argA returnTypeA, Function argB returnTypeB) ->
            canMatch argA argB
                && canMatch returnTypeA returnTypeB

        (Custom typeIdA argsA, Custom typeIdB argsB) ->
            if typeIdA == typeIdB then
                List.zip
                    (OrderedSet.toList argsA)
                    (OrderedSet.toList argsB)
                    |> List.all (\(argA, argB) -> canMatch argA argB)
            else
                False
