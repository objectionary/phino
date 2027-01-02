-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module CLIParsersSpec (spec) where

import CLI.Parsers (optMaxMemory)
import Options.Applicative (defaultPrefs, execParserPure, getParseResult, info)
import Test.Hspec

spec :: Spec
spec =
  describe "--max-memory" $
    it "limits the heap to four gigabytes unless given" $
      getParseResult (execParserPure defaultPrefs (info optMaxMemory mempty) [])
        `shouldBe` Just (4 * 1024 * 1024 * 1024)
