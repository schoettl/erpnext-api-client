{-# LANGUAGE OverloadedStrings #-}

{- |
Description: Simple API client for ERPNext with minimal type requirements

This module provides basic API functions that work with JSON Values directly
and take DocType names as Text arguments, making it easier to use when you
don't want to define custom types.
-}
module ERPNext.Client.Simple (
    getDocList,
    getDoc,
    postDoc,
    putDoc,
    getMethodCall,
    postMethodCall,
    getMethodCallPlain,
    postMethodCallPlain,
    deleteDoc,
    mkSecret,
    mkConfig,
    getResponse,
    showJsonResponsePretty,
    showApiResponseDebug,
    uploadFile,
    defaultFileUploadParams,
    ApiResponse (..),
    FileUploadParams (..),
    Config,
    Secret,
) where

import Data.Aeson (FromJSON (..), Result (..), ToJSON, Value (..), decode, encode, fromJSON, withObject, (.:))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (bimap)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Text hiding (concatMap, length, map, null, show)
import Data.Text.Encoding (encodeUtf8)
import ERPNext.Client.Helper (showJsonPretty, urlEncode)
import Network.HTTP.Client (Manager, Request (..), RequestBody (..), Response (..), httpLbs, parseRequest, setQueryString)
import Network.HTTP.Client.MultipartFormData (formDataBody, partBS, partFileRequestBody)
import Network.HTTP.Types (Header, hAuthorization, hContentType, statusCode, statusMessage)

-- | API client configuration.
data Config = Config
    { baseUrl :: Text
    , apiKey :: Text
    , apiSecret :: Secret
    }

-- | Opaque type to store the API secret.
newtype Secret = Secret
    { getSecret :: Text
    }

-- | Create an API client configuration.
mkConfig ::
    -- | The API base URL, e.g. @https://erpnext.example.com/api"@.
    Text ->
    -- | The API key.
    Text ->
    -- | The API secret.
    Secret ->
    Config
mkConfig baseUrl apiKey apiSecret =
    Config
        { baseUrl = baseUrl
        , apiKey = apiKey
        , apiSecret = apiSecret
        }

-- | Create the API secret used together with the API key for authorization.
mkSecret :: Text -> Secret
mkSecret = Secret

-- | Data wrapper type just to parse the JSON returned by ERPNext.
newtype DataWrapper a = DataWrapper {getData :: a}
    deriving (Show)

instance (FromJSON a) => FromJSON (DataWrapper a) where
    parseJSON = withObject "DataWrapper" $ \obj -> do
        dataValue <- obj .: "data"
        return (DataWrapper dataValue)

-- | Message wrapper type to parse JSON returned by ERPNext remote method calls.
newtype MessageWrapper a = MessageWrapper {getMessage :: a}
    deriving (Show)

instance (FromJSON a) => FromJSON (MessageWrapper a) where
    parseJSON = withObject "MessageWrapper" $ \obj -> do
        messageValue <- obj .: "message"
        return (MessageWrapper messageValue)

-- | The API response.
data ApiResponse a
    = -- | The OK response.
      Ok
        -- | The server's full response including header information.
        (Response LBS.ByteString)
        -- | The returned JSON.
        Value
        -- | The result parsed from the returned JSON.
        a
    | -- | The error response.
      Err
        -- | The server's full response including header information.
        (Response LBS.ByteString)
        -- | If the response is valid JSON, 'Just' the returned JSON and
        -- the parse error message telling why 'Value' couldn't be parsed
        -- into @a@.
        (Maybe (Value, Text))
    deriving (Show)

instance Functor ApiResponse where
    fmap f (Ok response val x) = Ok response val (f x)
    fmap _ (Err response err) = Err response err

-- | Parameters for uploading a file via 'uploadFile'.
data FileUploadParams = FileUploadParams
    { fileUploadIsPrivate :: Bool
    -- ^ Whether to upload file as private
    , fileUploadDocName :: Maybe Text
    -- ^ Name of document to attach the file to, e.g. @Just "ITEM-0001"@
    , fileUploadDocType :: Maybe Text
    -- ^ DocType of document to attach the file to, e.g. @Just "Item"@
    , fileUploadFieldName :: Maybe Text
    -- ^ Field of the document the file is attached to, e.g. @Just "image"@
    }

defaultFileUploadParams :: FileUploadParams
defaultFileUploadParams =
    FileUploadParams
        { fileUploadIsPrivate = True
        , fileUploadDocName = Nothing
        , fileUploadDocType = Nothing
        , fileUploadFieldName = Nothing
        }

{- | Pretty-print JSON API response or print HTTP status and message
if response is no valid JSON.
-}
showJsonResponsePretty :: ApiResponse a -> String
showJsonResponsePretty (Ok _ val _) = showJsonPretty val
showJsonResponsePretty (Err _ (Just (val, _))) = showJsonPretty val
showJsonResponsePretty (Err _ Nothing) = "{}"

showApiResponseDebug :: ApiResponse a -> String
showApiResponseDebug response =
    "HTTP "
        ++ show (statusCode status)
        ++ " "
        ++ BS8.unpack (statusMessage status)
        ++ "\n\n"
        ++ body
  where
    status = responseStatus $ getResponse response
    body = case response of
        (Ok _ val _) -> showJsonPretty val
        (Err _ (Just (val, parsingError))) ->
            let mainOutput = "JSON parsing error: " <> unpack parsingError <> "\n\n" <> showJsonPretty val
                excOutput = maybe "" ("\n\nParsed \"exc\" field:\n" ++) $ extractExceptionTraceback val
             in mainOutput ++ excOutput
        (Err _ Nothing) -> "No valid JSON response."

-- | Extract and parse the "exc" field content from a JSON object.
extractExceptionTraceback :: Value -> Maybe String
extractExceptionTraceback (Object obj) = do
    String excStr <- KeyMap.lookup "exc" obj
    Array arr <- decode @Value $ LBS.fromStrict $ encodeUtf8 excStr
    let content = concatMap extractStringContent arr
    if null content then Nothing else Just content
  where
    extractStringContent (String s) = unpack s
    extractStringContent _ = ""
extractExceptionTraceback _ = Nothing

-- | Get the full response from the API response.
getResponse :: ApiResponse a -> Response LBS.ByteString
getResponse (Ok r _ _) = r
getResponse (Err r _) = r

-- | Create the API 'Request'.
createRequest :: Config -> Text -> BS.ByteString -> IO Request
createRequest config path method = do
    request <- parseRequest $ unpack (baseUrl config <> path)
    return
        request
            { method = method
            , requestHeaders = [mkAuthHeader config]
            }

-- | Create the API 'Request' with a JSON body.
createRequestWithBody :: (ToJSON a) => Config -> Text -> BS.ByteString -> a -> IO Request
createRequestWithBody config path method doc = do
    request <- parseRequest $ unpack (baseUrl config <> path)
    return
        request
            { method = method
            , requestHeaders = mkAuthHeader config : [(hContentType, encodeUtf8 "application/json")]
            , requestBody = RequestBodyLBS (encode doc)
            }

mkAuthHeader :: Config -> Header
mkAuthHeader config =
    let authToken = apiKey config <> ":" <> getSecret (apiSecret config)
     in (hAuthorization, encodeUtf8 $ "token " <> authToken)

parseGetResponse :: forall a. (FromJSON a) => Response LBS.ByteString -> ApiResponse a
parseGetResponse response =
    case decode @Value (responseBody response) of
        Just value -> case fromJSON value :: Result (DataWrapper a) of
            Success result -> Ok response value (getData result)
            Error err -> Err response (Just (value, pack err))
        Nothing -> Err response Nothing

parseDeleteResponse :: Response LBS.ByteString -> ApiResponse ()
parseDeleteResponse response =
    case decode @Value (responseBody response) of
        Just value -> case fromJSON value :: Result (DataWrapper Text) of
            Success (DataWrapper message)
                | message == "ok" -> Ok response value ()
                | otherwise -> Err response (Just (value, message))
            Error err -> Err response (Just (value, pack err))
        Nothing -> Err response Nothing

parseMethodResponse :: forall a. (FromJSON a) => Response LBS.ByteString -> ApiResponse a
parseMethodResponse response =
    case decode @Value (responseBody response) of
        Just value -> case fromJSON value :: Result (MessageWrapper a) of
            Success result -> Ok response value (getMessage result)
            Error err -> Err response (Just (value, pack err))
        Nothing -> Err response Nothing

{- | Get a list of documents for a given DocType name.

The passed query string is used as is. To properly encode it, use
'ERPNext.Helper.urlEncodeQueryString'.
It's a bit tricky because both, ERPNext and the http-client package
have certain expectations on how the query string must be encoded.

@
res <- getDocList manager config "Customer" (Just $ urlEncodeQueryString "fields=[\"customer_name\"]&page_limit_length=10")
@
-}
getDocList ::
    Manager ->
    Config ->
    -- | DocType name
    Text ->
    -- | Optional query string filter (used in URL as is)
    Maybe Text ->
    IO (ApiResponse [Value])
getDocList manager config docTypeName mFilter = do
    let path = "/resource/" <> urlEncode docTypeName <> maybe "" ("?" <>) mFilter
    request <- createRequest config path "GET"
    response <- httpLbs request manager
    return $ parseGetResponse response

-- | Get a single document by DocType name and document name.
getDoc ::
    Manager ->
    Config ->
    -- | DocType name
    Text ->
    -- | Document name
    Text ->
    IO (ApiResponse Value)
getDoc manager config docTypeName docName = do
    let path = "/resource/" <> urlEncode docTypeName <> "/" <> urlEncode docName
    request <- createRequest config path "GET"
    response <- httpLbs request manager
    return $ parseGetResponse response

-- | Create a new document.
postDoc ::
    Manager ->
    Config ->
    -- | DocType name
    Text ->
    -- | Document data as JSON
    Value ->
    IO (ApiResponse Value)
postDoc manager config docTypeName docData = do
    let path = "/resource/" <> urlEncode docTypeName
    request <- createRequestWithBody config path "POST" docData
    response <- httpLbs request manager
    return $ parseGetResponse response

{- | Update a document of a given DocType by name.

Warning: If the @docData@ contains a @name@ field which ends up in the
JSON request body, then ERPNext's behavior is unclear. E.g., @name = null@
will create a new document instead of updating the document
specified by the @docName@ function argument!
-}
putDoc ::
    Manager ->
    Config ->
    -- | DocType name
    Text ->
    -- | Document name
    Text ->
    -- | Updated document data as JSON
    Value ->
    IO (ApiResponse Value)
putDoc manager config docTypeName docName docData = do
    let path = "/resource/" <> urlEncode docTypeName <> "/" <> urlEncode docName
    request <- createRequestWithBody config path "PUT" docData
    response <- httpLbs request manager
    return $ parseGetResponse response

-- | Delete a document.
deleteDoc ::
    Manager ->
    Config ->
    -- | DocType name
    Text ->
    -- | Document name
    Text ->
    IO (ApiResponse ())
deleteDoc manager config docTypeName docName = do
    let path = "/resource/" <> urlEncode docTypeName <> "/" <> urlEncode docName
    request <- createRequest config path "DELETE"
    response <- httpLbs request manager
    return $ parseDeleteResponse response

-- | Helper function for method calls that handles the common logic.
remoteMethodCall ::
    -- | HTTP method (GET or POST)
    BS.ByteString ->
    Manager ->
    Config ->
    -- | Method name
    Text ->
    -- | Parameters
    [(Text, Maybe Text)] ->
    IO (ApiResponse Value)
remoteMethodCall httpMethod manager config methodName args = do
    response <- remoteMethodCallPlain httpMethod manager config methodName args
    return $ parseMethodResponse response

-- | Read-only remote method call using HTTP GET.
getMethodCall ::
    Manager ->
    Config ->
    -- | Method name, e.g. @frappe.auth.get_logged_user@.
    Text ->
    -- | Parameters for remote method call, passed as query string.
    [(Text, Maybe Text)] ->
    IO (ApiResponse Value)
getMethodCall = remoteMethodCall "GET"

-- | Remote method call using HTTP POST that can modify state on ERPNext.
postMethodCall ::
    Manager ->
    Config ->
    -- | Method name, e.g. @frappe.client.submit_doc@.
    Text ->
    -- | Parameters for remote method call, passed as query string.
    [(Text, Maybe Text)] ->
    IO (ApiResponse Value)
postMethodCall = remoteMethodCall "POST"

-- | Helper function for method calls that handles the common logic.
remoteMethodCallPlain ::
    -- | HTTP method (GET or POST)
    BS.ByteString ->
    Manager ->
    Config ->
    -- | Method name
    Text ->
    -- | Parameters
    [(Text, Maybe Text)] ->
    IO (Response LBS.ByteString)
remoteMethodCallPlain httpMethod manager config methodName args = do
    let path = "/method/" <> urlEncode methodName
    request <- createRequest config path httpMethod
    let args' = map (bimap encodeUtf8 (encodeUtf8 <$>)) args
    let requestWithArgs = setQueryString args' request
    httpLbs requestWithArgs manager

-- | Read-only remote method call using HTTP GET.
getMethodCallPlain ::
    Manager ->
    Config ->
    -- | Method name, e.g. @frappe.auth.get_logged_user@.
    Text ->
    -- | Parameters for remote method call, passed as query string.
    [(Text, Maybe Text)] ->
    IO (Response LBS.ByteString)
getMethodCallPlain =
    remoteMethodCallPlain "GET"

-- | Remote method call using HTTP POST that can modify state on ERPNext.
postMethodCallPlain ::
    Manager ->
    Config ->
    -- | Method name, e.g. @frappe.client.submit_doc@.
    Text ->
    -- | Parameters for remote method call, passed as query string.
    [(Text, Maybe Text)] ->
    IO (Response LBS.ByteString)
postMethodCallPlain =
    remoteMethodCallPlain "POST"

-- | Upload a file and optionally attach it to an existing document.
uploadFile ::
    Manager ->
    Config ->
    -- | File name, e.g. "img.jpg"
    Text ->
    -- | Raw file contents
    LBS.ByteString ->
    -- | Optional request params
    FileUploadParams ->
    IO (ApiResponse Value)
uploadFile manager config fileName fileContents args = do
    request <- createRequest config "/method/upload_file" "POST"
    requestWithBody <-
        formDataBody
            ( [ partFileRequestBody "file" (unpack fileName) (RequestBodyLBS fileContents)
              , partBS "is_private" (if fileUploadIsPrivate args then "1" else "0")
              ]
                ++ maybe
                    []
                    (\(doctype, docname) -> [partBS "doctype" (encodeUtf8 doctype), partBS "docname" (encodeUtf8 docname)])
                    ((,) <$> fileUploadDocType args <*> fileUploadDocName args)
                ++ maybe [] (\fieldname -> [partBS "fieldname" (encodeUtf8 fieldname)]) (fileUploadFieldName args)
            )
            request
    response <- httpLbs requestWithBody manager
    return $ parseMethodResponse response
