-- | Bind the shop provider to the pure catalogue and booking projection.
module Swwstructor.Projection
  ( module Webmonad.Contrib.Projection
  , catalogListing
  ) where

import Data.Text (Text)
import Swwstructor.Plugins.StripeCatalog (CatalogItem (ciSeats), catalogProduct)
import Webmonad.Contrib.Projection

-- | Reuse the host's policy about which ticket sizes allow direct checkout.
catalogListing :: (Text -> Maybe Int) -> CatalogItem -> Listing
catalogListing classify item = Listing (catalogProduct item) (classify (ciSeats item))
