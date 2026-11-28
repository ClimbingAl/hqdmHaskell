{-# LANGUAGE DeriveGeneric #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}

-- |
-- Module      :  HqdmQueries
-- Description :  Module with Query functions to apply to HQDM AllAsData Triples
-- Copyright   :  (c) CIS Ltd
-- License     :  Apache-2.0
--
-- Maintainer  :  aristotlestarteditall@gmail.com
-- Stability   :  experimental
-- Portability :  portable (albeit for HQDM All As Data applications)
--
-- Functions to apply to HQDM AllAsData triples and associated Binary Relations
-- encoded separately. Some functions are not intended for regular use but are
-- provided for loading the original Relation specifications from HQDM.exp. 
--
-- Functions also provided to render the outputs as printable text.

module HqdmQueries (
    attribute,
    ending,
    beginning,
    part,
    set,
    order,
    emergent,
    nameAttribute,
    aggregatedInto,
    componentOf,
    memberOfKind,
    represents,
    filterForObjectOfType,
    filterRelsBy,
    filterRelsByAttribute,
    filterRelsByNameAttribute,
    filterRelsByBeginning,
    filterRelsByEnding,
    filterRelsByPart,
    filterRelsBySet,
    filterRelsByBrelAndRangeId,
    transitiveQueryFromLeft,
    transitiveQueryFromRight
)
where

import qualified HqdmRelations
import qualified HqdmLib
import Data.String (String)
import Data.UUID (UUID, fromString, toString)
import Data.Maybe (fromJust)

part::HqdmRelations.RelationId
part = fromJust $ fromString "be900942-8601-4254-9a12-d87a5bfa05d3"

set::HqdmRelations.RelationId
set = fromJust $ fromString "2db5490e-01d0-491e-bd64-67ac616f65a0"

order::HqdmRelations.RelationId
order = fromJust $ fromString "cfb37186-d2d6-48de-a418-6197bdf0a7b0"

emergent::HqdmRelations.RelationId
emergent = fromJust $ fromString "f533fac8-d228-4c10-8799-a26fe6ea16a4"

attribute::HqdmRelations.RelationId
attribute = fromJust $ fromString "69b0e5b9-3be2-4ec3-a9a6-bb5b523d4b32"

beginning::HqdmRelations.RelationId
beginning = fromJust $ fromString "96c965a9-ec3e-47f2-b18e-b67147bc0873"

ending::HqdmRelations.RelationId
ending = fromJust $ fromString "aee002be-0529-4b80-82b0-0a6bcca34e48"

nameAttribute::HqdmRelations.RelationId
nameAttribute = fromJust $ fromString "fe987366-a8ad-48fa-8821-73f54f6df180"

hqdmTypeRel::UUID 
hqdmTypeRel = fromJust $ fromString "7e249a64-9f13-47d3-a232-562a3d080198"

represents::UUID
represents = fromJust $ fromString "e24858f8-1966-41e8-8e07-ccfe138c4757"

componentOf::UUID
componentOf = fromJust $ fromString "5df20202-283c-4273-9551-456cc182dd0d"

aggregatedInto::UUID
aggregatedInto = fromJust $ fromString "5ec56b95-7945-45ce-b3eb-c96bda096cc9"

memberOfKind::UUID
memberOfKind = fromJust $ fromString "6e23c714-9241-4132-aa7b-82391c6a60b7"


-- | filterRelsBy
-- Filter the given HqdmAllAsData joined triples by a given set of relations (relSet)
-- This filtering is done by finding the all the sub-binary relation sets of the given set
-- and returning only the joined triples that are ordered pairs from those sets.
filterRelsBy :: HqdmRelations.RelationId -> [HqdmLib.BinaryRelation] -> [HqdmRelations.HqdmBinaryRelation] -> [HqdmLib.BinaryRelation]
filterRelsBy relSet tpls brels = go tpls
    where
        subBrels = concat $ HqdmRelations.findSubBinaryRelationTreeFast' [[relSet]] brels

        go tpls = [values | values <- tpls, HqdmLib.predicate values `elem` subBrels]

filterRelsByPart::[HqdmLib.BinaryRelation] -> [HqdmRelations.HqdmBinaryRelation] -> [HqdmLib.BinaryRelation]
filterRelsByPart = filterRelsBy part

filterRelsBySet::[HqdmLib.BinaryRelation] -> [HqdmRelations.HqdmBinaryRelation] -> [HqdmLib.BinaryRelation]
filterRelsBySet = filterRelsBy set

filterRelsByBeginning::[HqdmLib.BinaryRelation] -> [HqdmRelations.HqdmBinaryRelation] -> [HqdmLib.BinaryRelation]
filterRelsByBeginning = filterRelsBy beginning

filterRelsByEnding::[HqdmLib.BinaryRelation] -> [HqdmRelations.HqdmBinaryRelation] -> [HqdmLib.BinaryRelation]
filterRelsByEnding = filterRelsBy ending

filterRelsByAttribute::[HqdmLib.BinaryRelation] -> [HqdmRelations.HqdmBinaryRelation] -> [HqdmLib.BinaryRelation]
filterRelsByAttribute = filterRelsBy attribute

filterRelsByNameAttribute::[HqdmLib.BinaryRelation] -> [HqdmRelations.HqdmBinaryRelation] -> [HqdmLib.BinaryRelation]
filterRelsByNameAttribute = filterRelsBy nameAttribute

-- filterRelsBy BrelId and RangeId
filterRelsByBrelAndRangeId :: HqdmRelations.RelationId -> HqdmLib.Id -> [HqdmLib.BinaryRelation] -> [HqdmRelations.HqdmBinaryRelation] -> [HqdmLib.BinaryRelation]
filterRelsByBrelAndRangeId relSet rangeId tpls brels = go tpls
    where
        subBrels = concat $ HqdmRelations.findSubBinaryRelationTreeFast' [[relSet]] brels

        go tpls = [values | values <- tpls, (HqdmLib.predicate values `elem` subBrels) && (HqdmLib.object values == rangeId)]

-- Named Object Type Filter
filterForObjectOfType::[HqdmLib.BinaryRelation] -> HqdmLib.Id -> [UUID] 
filterForObjectOfType tpls typeName = [HqdmLib.subject values | values <- tpls, (typeName == HqdmLib.object values) && (hqdmTypeRel == HqdmLib.predicate values)]

-- | transitiveQueryFromLeft
-- Recursively find all the connected ids based on a specified list of binary relations with nodeIds applied from the left (e.g. <a rel b>, the node given is treated as a)
--    relSet  : The ids of the binary relation sets that are included in the transitive search (may include the computed set of sub-binrary relation sets)
--    tpls    : The dataset that contains the objects (as triples) to be queried
--    newNodeIds : The nodeId (or nodeIds) that the query is being made from (initially this may just be a single node)
--    nodeIds : The accumulated list of results
transitiveQueryFromLeft::[HqdmRelations.RelationId] -> [HqdmLib.BinaryRelation] -> [HqdmLib.Id] -> [[HqdmLib.Id]] -> [[HqdmLib.Id]]
transitiveQueryFromLeft relSet tpls newNodeIds nodeIds = go relSet tpls nodeIds
  where
    connectedNodes = [HqdmLib.object values | values <- tpls, (HqdmLib.predicate values  `elem` relSet) && (HqdmLib.subject values `elem` newNodeIds)]
    newNodes = HqdmLib.deleteItemsFromList connectedNodes (concat nodeIds) -- This is to make the function more efficient and add a defence against circularity

    go relSet tpls nodeIds
      | null newNodes = nodeIds
      | otherwise =  transitiveQueryFromLeft relSet tpls newNodes (nodeIds ++ [newNodes])

-- | transitiveQueryFromRight
-- Recursively find all the connected ids based on a specified list of binary relations with nodeIds applied from the right (e.g. <a rel b>, the node given is treated as b)
-- This is (roughly) equivalent to a transitive query for the inverse relations, if they were fully specified and used.
--    relSet  : The ids of the binary relation sets that are included in the transitive search (may include the computed set of sub-binrary relation sets)
--    tpls    : The dataset that contains the objects (as triples) to be queried
--    newNodeIds : The nodeId (or nodeIds) that the query is being made from (initially this may just be a single node)
--    nodeIds : The accumulated list of results
transitiveQueryFromRight::[HqdmRelations.RelationId] -> [HqdmLib.BinaryRelation] -> [HqdmLib.Id] -> [[HqdmLib.Id]] -> [[HqdmLib.Id]]
transitiveQueryFromRight relSet tpls newNodeIds nodeIds = go relSet tpls nodeIds
  where
    connectedNodes = [HqdmLib.subject values | values <- tpls, (HqdmLib.predicate values  `elem` relSet) && (HqdmLib.object values `elem` newNodeIds)]
    newNodes = HqdmLib.deleteItemsFromList connectedNodes (concat nodeIds) -- This is to make the function more efficient and add a defence against circularity

    go relSet tpls nodeIds
      | null newNodes = nodeIds
      | otherwise =  transitiveQueryFromRight relSet tpls newNodes (nodeIds ++ [newNodes])