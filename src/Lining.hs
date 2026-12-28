{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Lining (toSingleLine, LineFormat (..), withLineFormat, ToSingleLine) where

import CST

withLineFormat :: (ToSingleLine a) => LineFormat -> a -> a
withLineFormat MULTILINE node = node
withLineFormat SINGLELINE node = toSingleLine node
withLineFormat COMPACT node = flattened NO_TAB node

toSingleLine :: (ToSingleLine a) => a -> a
toSingleLine = flattened TAB'

data LineFormat = SINGLELINE | MULTILINE | COMPACT
  deriving (Show, Eq)

class ToSingleLine a where
  flattened :: TAB -> a -> a

instance ToSingleLine EXPRESSION where
  flattened _ EX_FORMATION{lsb, binding = bd@BI_EMPTY{}, rsb} = EX_FORMATION lsb NO_EOL NO_TAB bd NO_EOL NO_TAB rsb
  flattened pad EX_FORMATION{..} = EX_FORMATION lsb NO_EOL pad (flattened pad binding) NO_EOL pad rsb
  flattened pad EX_DISPATCH{..} = EX_DISPATCH (flattened pad expr) space attr
  flattened pad EX_APPLICATION{..} = EX_APPLICATION (flattened pad expr) space NO_EOL pad (flattened pad argument) NO_EOL pad indent
  flattened pad EX_PHI_MEET{..} = EX_PHI_MEET prefix idx (flattened pad expr)
  flattened pad EX_PHI_AGAIN{..} = EX_PHI_AGAIN prefix idx (flattened pad expr)
  flattened pad EX_SINGLE{..} = EX_SINGLE (flattened pad pair) space (flattened pad formation)
  flattened _ expr = expr

instance ToSingleLine APP_BINDING where
  flattened pad APP_BINDING{..} = APP_BINDING (flattened pad pair)

instance ToSingleLine BINDING where
  flattened pad BI_PAIR{..} = BI_PAIR (flattened pad pair) (flattened pad bindings) TAB'
  flattened pad BI_META{..} = BI_META meta (flattened pad bindings) TAB'
  flattened _ bd = bd

instance ToSingleLine BINDINGS where
  flattened pad BDS_PAIR{..} = BDS_PAIR NO_EOL TAB' (flattened pad pair) (flattened pad bindings)
  flattened pad BDS_META{..} = BDS_META NO_EOL TAB' meta (flattened pad bindings)
  flattened _ bds = bds

instance ToSingleLine PAIR where
  flattened pad PA_TAU{..} = PA_TAU attr arrow (flattened pad expr)
  flattened pad PA_FORMATION{..} = PA_FORMATION attr voids arrow (flattened pad expr)
  flattened _ pair = pair

instance ToSingleLine APP_ARGUMENT where
  flattened pad (AA_TAU tau) = AA_TAU (flattened pad tau)
  flattened pad (AA_TAUS taus) = AA_TAUS (flattened pad taus)

instance ToSingleLine SET where
  flattened pad ST_BINDING{..} = ST_BINDING (flattened pad binding)
  flattened _ st = st

instance ToSingleLine NUMBER where
  flattened pad LENGTH{..} = LENGTH (flattened pad binding)
  flattened _ num = num

instance ToSingleLine COMPARABLE where
  flattened _ comp@CMP_ATTR{} = comp
  flattened pad CMP_EXPR{..} = CMP_EXPR (flattened pad expr)
  flattened pad CMP_NUM{..} = CMP_NUM (flattened pad num)

instance ToSingleLine CONDITION where
  flattened pad CO_BELONGS{..} = CO_BELONGS attr belongs (flattened pad set)
  flattened pad CO_LOGIC{..} = CO_LOGIC (map (flattened pad) conditions) operator
  flattened pad CO_NF{..} = CO_NF (flattened pad expr)
  flattened pad CO_ABSOLUTE{..} = CO_ABSOLUTE (flattened pad expr) belongs
  flattened pad CO_NOT{..} = CO_NOT (flattened pad condition)
  flattened pad CO_COMPARE{..} = CO_COMPARE (flattened pad left) equal (flattened pad right)
  flattened pad CO_MATCHES{..} = CO_MATCHES regex (flattened pad expr)
  flattened pad CO_PART_OF{..} = CO_PART_OF (flattened pad expr) (flattened pad binding)
  flattened pad CO_DISJOINT{..} = CO_DISJOINT attrs (map (flattened pad) groups)
  flattened pad CO_SUBSET{..} = CO_SUBSET attrs belongs (map (flattened pad) groups)
  flattened pad CO_FORMATION{..} = CO_FORMATION (flattened pad expr)
  flattened _ CO_EMPTY = CO_EMPTY

instance ToSingleLine EXTRA_ARG where
  flattened pad ARG_EXPR{..} = ARG_EXPR (flattened pad expr)
  flattened pad ARG_BINDING{..} = ARG_BINDING (flattened pad binding)
  flattened _ at@ARG_ATTR{} = at
  flattened _ bts@ARG_BYTES{} = bts

instance ToSingleLine EXTRA where
  flattened pad EXTRA{..} = EXTRA (flattened pad meta) func (map (flattened pad) args)
