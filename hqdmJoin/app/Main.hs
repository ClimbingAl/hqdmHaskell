{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      :  HqdmJoin Main
-- Description :  Join MagmaCore datasets with Pure Hqdm
-- Copyright   :  (c) CIS Ltd
-- License     :  Apache-2.0
--
-- Maintainer  :  aristotlestarteditall@gmail.com
-- Stability   :  experimental
-- Portability :  portable (albeit for HQDM All As Data applications)
--
-- Executable Main used to develop the join of a MagmaCore generated dataset with the prepared pure HQDM binary 
-- relation SETs and HQDM AllAsData and parse with Binary Relation cardinality and range checks

module Main (main) where

import HqdmLib (
    Id,
    BinaryRelation(..),
    BinaryRelation(subject, predicate, object),
    RelationPair,
    HqdmHasSupertype,
    )

import HqdmRelations(RelationId)

import StringUtils (
    joinStringsFromMap,
    listRemoveDuplicates,
    uuidV5FromString,
    stringTuplesFromTriples
    )

import TimeUtils (
    generateOrderRelations,
    headObjectIfTriplePresent,
    uuidV1Sort
    )

import qualified Data.Map as Map -- Perhaps use StringMap in the future
-- from bytestring
import qualified Data.ByteString.Lazy as BL
import Data.Csv (HasHeader (NoHeader), decode, encode)
import Data.Either (fromRight)
import Data.Maybe (catMaybes, fromJust)
import Data.UUID (UUID, fromString, toString)
import qualified Data.Vector as V
import Data.List (nub, sortOn)

-- Helper to grab the first element of a 3-tuple
fst3 :: (a, b, c) -> a
fst3 (x, _, _) = x

-- Constants

hqdmInputFilename::String
hqdmInputFilename = "../HqdmTypes_v5.csv"

hqdmOutputFilename::String
hqdmOutputFilename = "../HqdmTypes_v5aMapped.csv"

hqdmStringMapOutputFilename::String
hqdmStringMapOutputFilename = "../stringMap_HqdmTypes_v5aMapped.csv"

hasSuperclass::HqdmRelations.RelationId
hasSuperclass = fromJust $ fromString "7d11b956-0014-43be-9a3e-f89e2b31ec4f" -- has_superclass

hasSupertype::HqdmRelations.RelationId
hasSupertype = fromJust $ fromString "1f983e8a-7db1-4374-8fb1-7e8a432a967e" -- has_supertype

hqdmType::HqdmRelations.RelationId
hqdmType = fromJust $ fromString "7e249a64-9f13-47d3-a232-562a3d080198" -- type

main :: IO ()
main = do
    --putStrLn ("Start HqdmJoin, load relations from " ++ hqdmRelationsInputFilename)

    hqdmTypesToMapInput <- fmap V.toList . decode NoHeader <$> BL.readFile hqdmInputFilename
    let hqdmTypesToMap               = fromRight [] hqdmTypesToMapInput :: [CsvRow]
        (updatedRows, maybeMappings) = unzip (map (transformRow uuidV5FromString) hqdmTypesToMap)
        sortedRows                   = sortOn fst3 updatedRows
        sortedMappings               = sortOn fst (nub (catMaybes maybeMappings)) :: [UuidMapping]

    BL.writeFile hqdmOutputFilename (encode sortedRows)
    BL.writeFile hqdmStringMapOutputFilename (encode sortedMappings)

type CsvRow = (String, String, String)
type UuidMapping = (String, String)

transformRow :: (String -> UUID) -> CsvRow -> (CsvRow, Maybe UuidMapping)
transformRow uuidV5FromString (col1, col2, col3) =
    let col2' = mapRelationToUuid col2
    in case fromString col3 of
        Just existingUuid ->
            ((col1, col2', toString existingUuid), Nothing)
        Nothing ->
            let v5Str = toString (uuidV5FromString col3)
            in ((col1, col2', v5Str), Just (v5Str, col3))


mapRelationToUuid :: String -> String
mapRelationToUuid "type"           = "7e249a64-9f13-47d3-a232-562a3d080198"
mapRelationToUuid "has_supertype"  = "1f983e8a-7db1-4374-8fb1-7e8a432a967e"
mapRelationToUuid "has_superclass" = "7d11b956-0014-43be-9a3e-f89e2b31ec4f"
mapRelationToUuid other            = other -- Fallback in case of unexpected values or headers


