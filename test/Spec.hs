-- free-alacarte

-- Copyright © Josep Bigorra <jjbigorra@gmail.com>

-- free-alacarte is free software: you can redistribute it and/or modify
-- it under the terms of the Lesser GNU General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.

-- free-alacarte is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- Lesser GNU General Public License for more details.

-- You should have received a copy of the Lesser GNU General Public License
-- along with free-alacarte.  If not, see <https://www.gnu.org/licenses/>.

import Free.AlaCarte.Test
import Relude
import Test.Hspec

main :: IO ()
main = hspec $ do
  freealacarteSpec
