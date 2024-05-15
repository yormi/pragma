module Type.Context.Data
    ( Error(..)
    , Context
    , add
    , asMap
    , context
    , lookup
    ) where

import qualified Control.Monad as Monad
import qualified Data.Map as Map

import AST.Identifier (DataId)
import qualified AST.Module as M
import AST.TypeAnnotation (TypeAnnotation)
import qualified Type.Model as T


newtype Context
    = Context (Map DataId TypeAnnotation)
    deriving (Eq, Show)


data Error
    = DataNameAlreadyExistsInScope
    deriving (Eq, Show)


initialContext :: Context
initialContext =
    Context Map.empty


context :: [M.TopLevel] -> Either Error Context
context topLevels =
    Monad.foldM
        ( \resultingContext topLevel ->
            case topLevel of
                M.Function { M.functionName, M.typeAnnotation } ->
                    add functionName typeAnnotation resultingContext

                M.SumType {} -> do
                    return resultingContext

                M.Record {} -> do
                    return resultingContext
        )
        initialContext
        topLevels


add :: DataId -> TypeAnnotation -> Context -> Either Error Context
add dataId typeInfo (Context c) =
    if Map.member dataId c then
        Left DataNameAlreadyExistsInScope
    else
        Map.insert dataId typeInfo c
            |> Context
            |> Right


lookup :: DataId -> Context -> Maybe TypeAnnotation
lookup dataId (Context c) =
    Map.lookup dataId c


asMap :: Context -> Map DataId TypeAnnotation
asMap (Context c) =
    c
