{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- |
-- Module      :  HQDM Main
-- Description :  Basic inspection of HQDM AllAsData Triples using HqdmLib functions
-- Copyright   :  (c) CIS Ltd
-- License     :  Apache-2.0
--
-- Maintainer  :  aristotlestarteditall@gmail.com
-- Stability   :  experimental
-- Portability :  portable (albeit for HQDM All As Data applications)
--
-- Executable Main that reads in HQDM AllAsData triples and parses them using the
-- HqdmLib functions.  Includes querying individual HQDM Entity Types by NodeId,
-- finding subtypes and supertypes of given NodeIds, subtype and supertype Trees
-- and computing the inheritance of relations given in HQDM AllAsData.
--
-- HQDM AllAsData Triples are now handled using the Haskell Data.UUID data type.

module Main (main) where

import HqdmLib
    ( Id,
      BinaryRelation(..),
      RelationPair(..),
      HqdmHasSupertype,
      FromRecord,
      ToRecord,
      headIfUUIDPresent,
      getSubjects,
      getPredicates,
      uniqueIds,
      lookupHqdmOne,
      lookupHqdmTypeFromAll,
      lookupHqdmIdsFromTypePredicates,
      lookupHqdmType,
      lookupSubtypes,
      lookupSubtypeOf,
      lookupSupertypeOf,
      lookupSupertypesOf,
      findSupertypeTree,
      printableTypeTree,
      findSubtypeTree,
      findInheritedRels,
      collapseInheritedRels,
      printableRelationPairs )
import HqdmInspection (howmanyNodes)
import HqdmIds
    ( individual,
      class_of_spatio_temporal_extent,
      biological_object,
      state_of_physical_object,
      hqdmClass,
      thing )

import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromJust)
import Data.Csv (HasHeader( NoHeader ), decode)
import qualified Data.Vector as V
import Data.Either ( fromRight )
import Data.UUID (toString, fromString)
--import qualified Data.Text as Text (take, drop)

-- Constants
hqdmInputFilename::String
hqdmInputFilename = "../HqdmTypes_v5Mapped.csv"

slice::Int -> Int -> String -> String
slice a b = take (b-a) . drop a

exportHqdmConstants :: [(String, String)] -> String
exportHqdmConstants tpls = concatMap (\ x -> (snd x) ++ "::String\n" ++ (snd x) ++ " = \"" ++ (fst x) ++ "\"\n\n") tpls

main :: IO ()
main = do

    csvData <- BL.readFile hqdmInputFilename

    -- Decode returns an Either String (V.Vector BinaryRelation)
    let decodeResult = decode @HqdmLib.BinaryRelation NoHeader csvData

    case decodeResult of
        Left err -> do
            putStrLn "❌ CSV Parsing Failed!"
            putStrLn err  -- This will print the exact failure reason

        Right vectorModel -> do
            let hqdmInputModel = V.toList vectorModel
            putStr "\n\nLoaded Data Successfully\n\n"

            let hqdmRawNodes = HqdmLib.getSubjects hqdmInputModel
            let uniqueNodes = HqdmLib.uniqueIds hqdmRawNodes

            putStr "Number of ids is:\n\n"
            print (length uniqueNodes)

    binaryRelations <- fmap V.toList . decode @HqdmLib.BinaryRelation NoHeader <$> BL.readFile hqdmInputFilename

    let hqdmInputModel = fromRight [] binaryRelations
    --print hqdmInputModel
    putStr "\n\nLoaded Data\n\n"

    let hqdmRawNodes = HqdmLib.getSubjects hqdmInputModel

    -- Generate list of all iris    
    let uniqueNodes = HqdmLib.uniqueIds hqdmRawNodes

    --putStr "\n\nList of ids:\n\n"
    --print uniqueNodes

    putStr "\nNumber of ids is:\n\n"
    print (length uniqueNodes)

    -- Exercise functions to find the thing object's relations (triples) and then the type predicate for thing
    putStr "\nGet the entire Thing object type:\n\n"
    let thingObj = HqdmLib.lookupHqdmOne thing hqdmInputModel
    let thingType = HqdmLib.lookupHqdmType thingObj
    print ( "Thing type UUID: " ++ maybe "" toString thingType)

    putStr ("\nTry another function to get an Object (" ++ toString biological_object ++ "):\n\n")
    putStr (maybe "" toString (HqdmLib.headIfUUIDPresent $ HqdmLib.lookupHqdmTypeFromAll hqdmInputModel biological_object))

    -- Find the subtypes of a given thing
    putStr "\n\nGet the subtypes of class_of_spatio_temporal_extent:\n\n"
    let subtypes = HqdmLib.lookupSubtypes hqdmInputModel
    -- Use constants above for thing or classOfSpatiotemporalextent
    let thingSubtypes = HqdmLib.lookupSubtypeOf class_of_spatio_temporal_extent subtypes
    print thingSubtypes

    -- Find the supertypes of a given thing
    -- putStr "\nGet the names of supertypes of given thing:\n\n"
    --let thingSupertypeNames = findHqdmTypesInList (lookupSupertypeOf class_of_spatio_temporal_extent subtypes) hqdmInputModel
    --print thingSupertypeNames

    putStr "\nGet the supertypes ids of given [hqdmClass]:\n\n"
    let thingSupertypes = HqdmLib.lookupSupertypesOf [hqdmClass] subtypes
    print (concatMap (\x -> toString x ++ ", ") (concat thingSupertypes))

    putStr "\nGet the supertypes of THING (should be []):\n\n"
    let thingSupertype = HqdmLib.lookupSupertypeOf thing subtypes
    print (concatMap (\x -> toString x ++ ", ") thingSupertype)

    ----------------------------------------------

    let hqdmRawPredicates = HqdmLib.getPredicates hqdmInputModel
    let uniquePredicates = HqdmLib.uniqueIds hqdmRawPredicates

    putStr "\n\nList of predicates:\n\n"
    print uniquePredicates

    putStr "\nNumber of predicates is (shoule be 3):\n\n"
    print (length uniquePredicates)

    -- Get Top Level Thing

    putStr "\n\nHow many thing nodes (not a very clever test as it is really just testing if the the string is in the unique list):\n\n"
    let numThings = howmanyNodes (== thing) uniqueNodes
    print numThings

    ---------------------------------------------
    -- Find the supertypes all the way to thing by recursion
    putStr "\nSupertype tree of individual is:\n\n"
    let stTree = HqdmLib.findSupertypeTree [[individual]] subtypes
    print stTree

    putStr "\nPrintable Supertype tree of individual is:\n\n"
    let printableStTree = HqdmLib.printableTypeTree (reverse stTree) hqdmInputModel ""
    putStr printableStTree

    -- Find the subtypes all the way to the lowest accessible node by recursion
    putStr "\nSubtype tree of stateOfPhysicalObject is:\n\n"
    let sbtTree = HqdmLib.findSubtypeTree [[state_of_physical_object]] subtypes
    print sbtTree

    putStr "\nPrintable Type tree of stateOfPhysicalObject is:\n\n"
    let printableSbtTree = HqdmLib.printableTypeTree sbtTree hqdmInputModel ""
    putStr printableSbtTree

    -- Take the result and compose a list of the relations inherited down the tree, via all paths
    ---- Take each hqdm type (by node id), calculate its relations (predicate and object (object aka. range)) and write out in EXPRESS-like format
    putStr "\nRelation pairs in supertype tree:\n\n"
    let stRels = HqdmLib.findInheritedRels (concat stTree) hqdmInputModel []
    print stRels

    putStr "\nPrintable relation pairs in supertype tree:\n\n"
    let printableStRels = HqdmLib.printableRelationPairs (reverse stRels)
    putStr printableStRels

    ---- Allow summary that just has predicates collapsed without ranges
    putStr "\nCollapse relation pairs to unique predicate names:\n\n"
    let collapsedStRels = HqdmLib.collapseInheritedRels stRels
    print collapsedStRels

    -- Add Cardinalities as type patterns

    -- Generate Haskell constants from input data for HqdmIds Module
    -- Make list of pairs... [[UniqueNodes], [nodeTypeNames]]
    let namedUniqueNodes = fmap (\ x -> HqdmLib.lookupHqdmType $ HqdmLib.lookupHqdmOne x hqdmInputModel) uniqueNodes
    --let unlistedNamedUniqueNodes = concat namedUniqueNodes
    --let slicedNamedNodes = fmap (\ x -> slice 5 (length x) x) namedUniqueNodes
    let namedUuidNodesAsStrings = fmap (maybe "" toString) namedUniqueNodes
    let uniqueNodesAsStrings = fmap toString uniqueNodes
    let hqdmTypeIdsAndNames = zip uniqueNodesAsStrings namedUuidNodesAsStrings
    let hqdmConstants = exportHqdmConstants hqdmTypeIdsAndNames

    -- Use this to output HQDM Constants for use in HqdmIds.hs.  Beware class::String.  Must change to something else like hqdmClass.
    putStr hqdmConstants

    -- Test the lookupHqdmIdsFromTypePredicates :: [BinaryRelation] -> String -> [Id] function
    let idOfThing = HqdmLib.lookupHqdmIdsFromTypePredicates hqdmInputModel (fromJust $ fromString "ba93796a-c576-57ef-b307-64d3c7bf5324")
    putStr "\n\nId of thing is:\n"
    print (head idOfThing)

    putStr "\n\nDone\n"

