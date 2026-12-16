-- free-alacarte --- the test suite's entry point
--
-- SPDX-License-Identifier: MIT
-- Copyright © Josep Bigorra <jjbigorra@gmail.com>

import Free.AlaCarte.Test
import Relude
import Test.Hspec

main :: IO ()
main = hspec $ do
  freealacarteSpec
