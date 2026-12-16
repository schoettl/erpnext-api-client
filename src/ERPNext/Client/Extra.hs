{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module ERPNext.Client.Extra (
    getDocUrl,
    getDocUrlByName,
    getDocListUrl,
    isErr,
    isOk,
    toDay,
    fromDay,
    toLocalTime,
    fromLocalTime,
) where

import Data.Text
import Data.Time
import ERPNext.Client

isOk :: ApiResponse a -> Bool
isOk (Ok{}) = True
isOk (Err{}) = False

isErr :: ApiResponse a -> Bool
isErr = not . isOk

-- | Get the ERPNext URL for a document given by name.
getDocUrlByName :: forall a. (IsDocType a) => Text -> Text -> Text
getDocUrlByName baseUrl name = baseUrl <> "/desk/" <> normalizeDocTypeName (docTypeName @a) <> "/" <> name
  where
    normalizeDocTypeName :: Text -> Text
    normalizeDocTypeName = replace " " "-" . toLower

-- | Get the ERPNext URL for a given document.
getDocUrl :: forall a. (IsDocType a) => Text -> a -> Text
getDocUrl baseUrl doc = getDocUrlByName @a baseUrl (docName doc)

-- | Get the ERPNext list URL for a given document.
getDocListUrl :: forall a. (IsDocType a) => Text -> Text -> Text
getDocListUrl baseUrl queryString = getDocUrlByName @a baseUrl "view/list" <> queryString

{- | Convert ERPNext date representation to 'Day'.

>>> toDay $ pack "2026-11-19"
Just 2026-11-19
-}
toDay :: Text -> Maybe Day
toDay = parseTimeM True defaultTimeLocale "%Y-%m-%d" . unpack

fromDay :: Day -> Text
fromDay = pack . formatTime defaultTimeLocale "%Y-%m-%d"

{- | Convert ERPNext local timestamp representation to 'LocalTime'.

>>> toLocalTime $ pack "2026-11-19 20:18:00.123"
Just 2026-11-19 20:18:00.123
-}
toLocalTime :: Text -> Maybe LocalTime
toLocalTime = parseTimeM True defaultTimeLocale "%Y-%m-%d %H:%M:%S%Q" . unpack

fromLocalTime :: LocalTime -> Text
fromLocalTime = pack . formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S%Q"
