module Type.Context.Model
    ( Context(..)
    , Error(..)
    , addLetDefinition
    , context
    , lookupReference
    , references
    ) where

import qualified Data.Map as Map

import AST.Identifier (DataId, ReferenceId)
import AST.TypeAnnotation (TypeAnnotation)
import qualified AST.Identifier as Identifier
import qualified AST.Module as M
import qualified Type.Model as T
import qualified Type.Context.Data as Data
import qualified Type.Context.Type as Type
import qualified Type.Context.Constructor as Constructor
import qualified Utils.Either as Either

import qualified Type.Constraint.Reference as Reference


data Context
    = Context
        { type_ :: Type.Context
        , constructor :: Constructor.Context
        , data_ :: Data.Context
        }
        deriving (Eq, Show)


data Error
    = TypeError Type.Error
    | ConstructorError
    | DataError Data.Error
    deriving (Eq, Show)


context :: [M.TopLevel] -> Either Error Context
context topLevels = do
    typeContext <-
        Type.context topLevels
            |> Either.mapLeft TypeError

    let constructorContext = Constructor.context topLevels

    dataContext <-
        Data.context topLevels
            |> Either.mapLeft DataError

    Context typeContext constructorContext dataContext
        |> return


addLetDefinition
    :: DataId -> TypeAnnotation -> Context -> Either Error Context
addLetDefinition dataId signature mainContext =
    let
        dataContext =
            data_ mainContext
    in
        Data.add dataId signature dataContext
            |> map (\d -> mainContext { data_ = d })
            |> Either.mapLeft DataError


lookupReference :: ReferenceId -> Context -> Maybe TypeAnnotation
lookupReference identifier mainContext =
    let
        specializedId =
            Identifier.dataOrConstructor identifier
    in
    case specializedId of
        Right dataId ->
            Data.lookup dataId (data_ mainContext)

        Left constructorId ->
            Constructor.lookup constructorId (constructor mainContext)


references :: Context -> Map Reference.Reference TypeAnnotation
references mainContext =
    Map.union
        (data_ mainContext
            |> Data.asMap
            |> Map.mapKeys Reference.fromDataId
        )
        (constructor mainContext
            |> Constructor.asMap
            |> Map.mapKeys Reference.fromConstructorId
        )
