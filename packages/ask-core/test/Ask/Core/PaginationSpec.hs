module Ask.Core.PaginationSpec (spec) where

import Ask.Core.Pagination
import Data.Aeson (Value (..), decode, encode, object, (.=))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Ask.Core.Pagination" $ do
  it "validates defaults, clamps per_page to maxPerPage, and rejects invalid inputs" $ do
    mkPageRequest defaultPaginationConfig Nothing Nothing
      `shouldBe` Right (PageRequest {page = 1, perPage = 15})
    mkPageRequest defaultPaginationConfig (Just 3) (Just 25)
      `shouldBe` Right (PageRequest {page = 3, perPage = 25})
    mkPageRequest defaultPaginationConfig (Just 2) (Just 500)
      `shouldBe` Right (PageRequest {page = 2, perPage = 100})
    pageOffset (PageRequest {page = 3, perPage = 15}) `shouldBe` 30

    mkPageRequest defaultPaginationConfig (Just 0) Nothing
      `shouldBe` Left "page must be >= 1"
    mkPageRequest defaultPaginationConfig (Just 1) (Just 0)
      `shouldBe` Left "per_page must be >= 1"

  it "computes PageMeta accurately for empty, exact, and middle pages" $ do
    let emptyRes = mkPaginated (PageRequest 1 15) 0 ([] :: [Int])
    emptyRes.meta
      `shouldBe` PageMeta
        { currentPage = 1
        , perPage = 15
        , total = 0
        , lastPage = 1
        , hasNext = False
        , hasPrev = False
        }

    let exactRes = mkPaginated (PageRequest 2 15) 30 ([16 .. 30] :: [Int])
    exactRes.meta
      `shouldBe` PageMeta
        { currentPage = 2
        , perPage = 15
        , total = 30
        , lastPage = 2
        , hasNext = False
        , hasPrev = True
        }

    let midRes = paginateList (PageRequest 2 2) (["a", "b", "c", "d", "e"] :: [String])
    midRes.items `shouldBe` ["c", "d"]
    midRes.meta
      `shouldBe` PageMeta
        { currentPage = 2
        , perPage = 2
        , total = 5
        , lastPage = 3
        , hasNext = True
        , hasPrev = True
        }

  it "supports Functor mapping and snake_case JSON serialization" $ do
    let pageRes = fmap (* 10) (paginateList (PageRequest 2 2) ([1, 2, 3] :: [Int]))
        expectedJson =
          object
            [ "data" .= ([30] :: [Int])
            , "meta"
                .= object
                  [ "current_page" .= (2 :: Int)
                  , "per_page" .= (2 :: Int)
                  , "total" .= (3 :: Int)
                  , "last_page" .= (2 :: Int)
                  , "has_next" .= False
                  , "has_prev" .= True
                  ]
            ]
    decode @Value (encode pageRes) `shouldBe` Just expectedJson
    decode @(Paginated Int) (encode pageRes) `shouldBe` Just pageRes
