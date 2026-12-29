module Domain.Types.ShowFilters
  ( ShowFilters (..),
  )
where

--------------------------------------------------------------------------------

import Domain.Types.Search (Search)
import Domain.Types.ShowSortBy (ShowSortBy)
import Effects.Database.Tables.ShowTags qualified as ShowTags
import Effects.Database.Tables.Shows qualified as Shows

--------------------------------------------------------------------------------

-- | The filters of the public shows list. A filter that is 'Nothing' is off.
data ShowFilters = ShowFilters
  { sfTag :: Maybe ShowTags.Id,
    sfStatus :: Maybe Shows.Status,
    sfSearch :: Maybe Search,
    sfSortBy :: Maybe ShowSortBy
  }
