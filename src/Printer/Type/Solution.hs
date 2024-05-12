module Printer.Type.Solution (print) where

import qualified Data.Map as Map

import qualified Printer.Type.Model as TypePrinter
import qualified Printer.Utils as Utils
import qualified Type.Model as Type
import Type.Constraint.Solver.Model.Solution (Solution)
import qualified Type.Constraint.Solver.Model.Solution as Solution
import qualified Type.Constraint.Reference as Reference
import qualified Utils.List as List
import qualified Utils.Tuple as Tuple


tab :: String
tab =
    "      "


print :: Solution -> String
print solution =
    let
        solutions =
            solution
                |> Map.toList
                |> map
                    (Tuple.mapFirst
                        (\(Type.TypePlaceholder n) -> "p" ++ show n)
                    )
                |> map
                    (\(variable, type_) ->
                        variable
                            ++ " :: "
                            ++ TypePrinter.print type_
                    )
                |> List.intercalate ("\n" ++ tab)
    in
    tab ++ solutions
