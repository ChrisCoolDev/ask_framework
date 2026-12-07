module Ask.Core.Pagination
  ( PaginationConfig (..)
  , defaultPaginationConfig
  , PageRequest (..)
  , defaultPageRequest
  , mkPageRequest
  , pageOffset
  , PageMeta (..)
  , Paginated (..)
  , mkPaginated
  , paginateList
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

-- | Bounds and defaults used when parsing pagination parameters.
data PaginationConfig = PaginationConfig
  { defaultPerPage :: !Int
  , maxPerPage :: !Int
  }
  deriving stock (Eq, Show)

-- | Default Laravel-style pagination configuration (15 per page, max 100).
defaultPaginationConfig :: PaginationConfig
defaultPaginationConfig =
  PaginationConfig
    { defaultPerPage = 15
    , maxPerPage = 100
    }

-- | Validated 1-indexed page and page size requested by a client.
data PageRequest = PageRequest
  { page :: !Int
  , perPage :: !Int
  }
  deriving stock (Eq, Show)

-- | Default first page request (page 1, 15 items per page).
defaultPageRequest :: PageRequest
defaultPageRequest =
  PageRequest
    { page = 1
    , perPage = 15
    }

-- | Validate and normalize optional @page@ and @per_page@ inputs against 'PaginationConfig'.
mkPageRequest :: PaginationConfig -> Maybe Int -> Maybe Int -> Either Text PageRequest
mkPageRequest cfg mPage mPerPage = do
  let p = fromMaybe 1 mPage
      rawPerPage = fromMaybe cfg.defaultPerPage mPerPage
  if p < 1
    then Left "page must be >= 1"
    else
      if rawPerPage < 1
        then Left "per_page must be >= 1"
        else
          let boundedMax = max 1 cfg.maxPerPage
              clampedPerPage = min boundedMax rawPerPage
           in Right
                PageRequest
                  { page = p
                  , perPage = clampedPerPage
                  }

-- | Compute the SQL @OFFSET@ corresponding to a 'PageRequest'.
pageOffset :: PageRequest -> Int
pageOffset req = (max 1 req.page - 1) * max 1 req.perPage

-- | Metadata returned alongside paginated items (serialized with snake_case JSON keys).
data PageMeta = PageMeta
  { currentPage :: !Int
  , perPage :: !Int
  , total :: !Int64
  , lastPage :: !Int
  , hasNext :: !Bool
  , hasPrev :: !Bool
  }
  deriving stock (Eq, Show)

instance ToJSON PageMeta where
  toJSON m =
    object
      [ "current_page" .= m.currentPage
      , "per_page" .= m.perPage
      , "total" .= m.total
      , "last_page" .= m.lastPage
      , "has_next" .= m.hasNext
      , "has_prev" .= m.hasPrev
      ]

instance FromJSON PageMeta where
  parseJSON = withObject "PageMeta" $ \o ->
    PageMeta
      <$> o .: "current_page"
      <*> o .: "per_page"
      <*> o .: "total"
      <*> o .: "last_page"
      <*> o .: "has_next"
      <*> o .: "has_prev"

-- | Standard paginated response envelope (@{"data": [...], "meta": {...}}@).
data Paginated a = Paginated
  { items :: ![a]
  , meta :: !PageMeta
  }
  deriving stock (Eq, Show, Functor)

instance ToJSON a => ToJSON (Paginated a) where
  toJSON p =
    object
      [ "data" .= p.items
      , "meta" .= p.meta
      ]

instance FromJSON a => FromJSON (Paginated a) where
  parseJSON = withObject "Paginated" $ \o ->
    Paginated
      <$> o .: "data"
      <*> o .: "meta"

-- | Construct a 'Paginated' response from a 'PageRequest', total item count, and page slice.
mkPaginated :: PageRequest -> Int64 -> [a] -> Paginated a
mkPaginated req totalCount pageItems =
  let safeTotal = max 0 totalCount
      safePerPage = max 1 req.perPage
      safePage = max 1 req.page
      perPageI64 = fromIntegral safePerPage :: Int64
      lastP = max 1 (fromIntegral ((safeTotal + perPageI64 - 1) `div` perPageI64))
   in Paginated
        { items = pageItems
        , meta =
            PageMeta
              { currentPage = safePage
              , perPage = safePerPage
              , total = safeTotal
              , lastPage = lastP
              , hasNext = safePage < lastP
              , hasPrev = safePage > 1
              }
        }

-- | Paginate an in-memory list (useful for unit tests and in-memory repositories).
paginateList :: PageRequest -> [a] -> Paginated a
paginateList req xs =
  let sliced = take (max 1 req.perPage) (drop (pageOffset req) xs)
   in mkPaginated req (fromIntegral (length xs)) sliced
