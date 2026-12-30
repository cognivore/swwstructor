-- | Compatibility import. New sites can depend on @webmonad-contrib@ directly.
module Swwstructor.Block (module Webmonad.Contrib.Block, safeHref) where

import Webmonad.Contrib.Block
import Webmonad.Contrib.Markdown (safeHref)
