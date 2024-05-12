module Type.Model
    ( Kind(..)
    , Type(..)
    , TypePlaceholder(..)
    ) where

import AST.Identifier (TypeId, TypeVariableId)
import Utils.OrderedSet (OrderedSet)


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
