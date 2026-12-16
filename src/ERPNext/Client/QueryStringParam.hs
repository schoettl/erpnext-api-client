{-# LANGUAGE OverloadedStrings #-}

module ERPNext.Client.QueryStringParam (
    QueryStringParam (..),
    renderQueryStringParams,
) where

import Data.Text hiding (map)
import ERPNext.Client.Filter
import ERPNext.Client.Helper

-- https://docs.frappe.io/framework/user/en/api/rest

data QueryStringParam
    = -- | If 'True', makes API returning query analysis info instead of data
      Debug Bool
    | -- | If 'False', makes API returning the data records as mixed-type arrays which cannot be parsed by this library (default: 'True')
      AsDict Bool
    | -- | Page offset (starts at 0)
      LimitStart Int
    | -- | Page size
      LimitPageLength Int
    | -- | Ascending order by given field
      Asc Fieldname
    | -- | Descending order by given field
      Desc Fieldname
    | -- | Select fields
      Fields [Fieldname]
    | -- | Filter terms combined with logical AND
      AndFilter [Filter]
    | -- | Filter terms combined with logical OR
      OrFilter [Filter]
    | -- | Parent DocType when querying a child table (@parent=@...)
      ParentDocType Text
    | CustomParam Text Text

renderQueryStringParam :: QueryStringParam -> Text
renderQueryStringParam qsParam =
    case qsParam of
        Debug b -> "debug=" <> tshow b
        AsDict b -> "as_dict=" <> tshow b
        LimitStart offset -> "limit_start=" <> tshow (max 0 offset)
        LimitPageLength n -> "limit=" <> tshow (max 0 n) -- it was named limit_page_length up to v13
        Asc field ->
            "order_by=" <> renderOrderBy field "asc"
        Desc field ->
            "order_by=" <> renderOrderBy field "desc"
        Fields fields ->
            "fields=" <> renderFields fields
        AndFilter filters ->
            "filters=" <> renderFilters filters
        OrFilter filters ->
            "or_filters=" <> renderFilters filters
        ParentDocType parent ->
            "parent=" <> urlEncode parent
        CustomParam x y ->
            x <> "=" <> y -- TODO: url encode?

renderFields :: [Fieldname] -> Text
renderFields fields =
    urlEncode ("[" <> intercalate "," (map quote fields) <> "]")

renderOrderBy :: Fieldname -> Text -> Text
renderOrderBy field order =
    urlEncode (field <> " " <> order)

{- | Render the query string for the URL.

>>> renderQueryStringParams []
""

>>> renderQueryStringParams [LimitStart 20, LimitPageLength 10]
"limit_start=20&limit=10"

>>> urlDecode $ renderQueryStringParams [Fields [pack "id", pack "name"], Asc (pack "idx")]
"fields=[\"id\",\"name\"]&order_by=idx asc"
-}
renderQueryStringParams :: [QueryStringParam] -> Text
renderQueryStringParams params = intercalate "&" (map renderQueryStringParam params)
