-----------------------------------------------------------------------------
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables   #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE TypeApplications      #-}
{-# LANGUAGE RecordWildCards       #-}
{-# LANGUAGE TypeOperators         #-}
{-# LANGUAGE TypeFamilies          #-}
{-# LANGUAGE LambdaCase            #-}
{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE PolyKinds             #-}
{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE UndecidableInstances  #-}
-----------------------------------------------------------------------------
module Servant.Miso.Client
  ( HasClient (..)
  , MimeRender (..)
  , MimeUnrender (..)
  , toClient
  , Request (..)
  , Response (..)
  , AsMisoClient
  , BearerToken (..)
  ) where
-----------------------------------------------------------------------------
import           Miso.JSON
import qualified Data.Map.Strict as M
import           GHC.TypeLits
import           Data.Proxy
import           Data.Singletons.Bool (SBoolI)
import           Servant.API hiding (MimeRender(..), MimeUnrender(..))
import           Servant.API.Modifiers (FoldRequired, RequiredArgument, foldRequiredArgument)
import           Servant.Auth (Auth)
import           Servant.API.Generic (GenericMode (..), GenericServant, ToServant, ToServantApi, fromServant)
import           Data.Kind
import           Data.Map (Map)
-----------------------------------------------------------------------------
import           Miso (JSVal, ToJSVal(..), fromJSValUnchecked, CONTENT_TYPE(..))
import qualified Miso.DSL as JS
import           Miso.FFI (fetch, Blob, ArrayBuffer, File, URLSearchParams, FormData, Response(..))
import           Miso.String
import qualified Miso.String as MS
-----------------------------------------------------------------------------
class HasClient (api :: k) where
  type ClientType api :: Type
  toClientInternal
    :: Proxy api
    -> Request
    -> ClientType api
-----------------------------------------------------------------------------
toClient
  :: HasClient api
  => MisoString
  -> Proxy api
  -> ClientType api
toClient baseUrl api =
  toClientInternal api emptyRequestState { _baseUrl = baseUrl }
-----------------------------------------------------------------------------
emptyRequestState :: Request
emptyRequestState = Request mempty mempty Nothing mempty mempty mempty (ms "")
-----------------------------------------------------------------------------
data Request
  = Request
  { _headers :: Map MisoString MisoString
  , _queryParams :: Map MisoString MisoString
  , _reqBody :: Maybe (IO JSVal)
  , _flags :: [MisoString]
  , _paths :: [MisoString]
  , _frags :: [MisoString]
  , _baseUrl :: MisoString
  }
-----------------------------------------------------------------------------
class Accept ctyp => MimeRender ctyp a where
  mimeRender :: Proxy ctyp -> a -> IO JSVal
-----------------------------------------------------------------------------
instance (ToJSVal a, ToJSON a) => MimeRender JSON a where
  mimeRender Proxy x = toJSVal (encode x)
-----------------------------------------------------------------------------
instance MimeRender OctetStream Blob where
  mimeRender Proxy = toJSVal
-----------------------------------------------------------------------------
instance MimeRender OctetStream ArrayBuffer where
  mimeRender Proxy = toJSVal
----------------------------------------------------------------------------
instance MimeRender OctetStream File where
  mimeRender Proxy = toJSVal
-----------------------------------------------------------------------------
instance MimeRender FormUrlEncoded URLSearchParams where
  mimeRender Proxy = toJSVal
-----------------------------------------------------------------------------
instance MimeRender FormUrlEncoded FormData where
  mimeRender Proxy = toJSVal
-----------------------------------------------------------------------------
instance MimeRender PlainText MisoString where
  mimeRender Proxy = toJSVal
-----------------------------------------------------------------------------
class Accept ctyp => MimeUnrender ctyp a where
  mimeUnrenderType :: Proxy ctyp -> Proxy a -> CONTENT_TYPE
  mimeUnrender :: Proxy ctyp -> JSVal -> IO (Either MisoString a)
-----------------------------------------------------------------------------
instance MimeUnrender OctetStream File where
  mimeUnrenderType Proxy Proxy = BLOB
  mimeUnrender Proxy = fmap pure . fromJSValUnchecked
-----------------------------------------------------------------------------
instance MimeUnrender OctetStream Blob where
  mimeUnrenderType Proxy Proxy = BLOB
  mimeUnrender Proxy = fmap pure . fromJSValUnchecked
-----------------------------------------------------------------------------
instance MimeUnrender OctetStream ArrayBuffer where
  mimeUnrenderType Proxy Proxy = ARRAY_BUFFER
  mimeUnrender Proxy = fmap pure . fromJSValUnchecked
-----------------------------------------------------------------------------
instance MimeUnrender PlainText MisoString where
  mimeUnrenderType Proxy Proxy = TEXT
  mimeUnrender Proxy = fmap pure . fromJSValUnchecked
-----------------------------------------------------------------------------
instance FromJSON json => MimeUnrender JSON json where
  mimeUnrenderType Proxy Proxy = JSON
  mimeUnrender Proxy jval = do
    value :: Value <- fromJSValUnchecked jval
    pure $ case fromJSON @json value of
      Success result -> Right result
      Error message -> Left (ms message)
-----------------------------------------------------------------------------
instance (KnownSymbol path, HasClient api) => HasClient (path :> api) where
  type ClientType (path :> api) = ClientType api
  toClientInternal Proxy req@Request{..} =
    toClientInternal (Proxy @api) req { _paths = _paths ++ [path] }
      where
        path = ms $ symbolVal (Proxy @path)
-----------------------------------------------------------------------------
instance (HasClient left, HasClient right) => HasClient (left :<|> right) where
  type ClientType (left :<|> right) = ClientType left :<|> ClientType right
  toClientInternal Proxy req =
    toClientInternal (Proxy @left) req :<|>
      toClientInternal (Proxy @right) req
-----------------------------------------------------------------------------
instance (ToMisoString a, HasClient api) => HasClient (Capture name a :> api) where
  type ClientType (Capture name a :> api) = a -> ClientType api
  toClientInternal Proxy req@Request{..} x =
    toClientInternal (Proxy @api) req { _paths = _paths ++ [toMisoString x] }
-----------------------------------------------------------------------------
instance (MimeRender t a, HasClient api) => HasClient (ReqBody (t ': ts) a :> api) where
  type ClientType (ReqBody (t ': ts) a :> api) = a -> ClientType api
  toClientInternal Proxy req body = toClientInternal (Proxy @api) req {
    _reqBody = Just (mimeRender (Proxy @t) body)
  , _headers = _headers req <> M.singleton (ms "Content-Type") (ms (show (contentType (Proxy @t))))
  }
-----------------------------------------------------------------------------
instance (KnownSymbol name, ToMisoString a, HasClient api) => HasClient (Header name a :> api) where
  type ClientType (Header name a :> api) = a -> ClientType api
  toClientInternal Proxy request@Request{..} x =
    toClientInternal (Proxy @api) request
      { _headers = M.insert name (toMisoString x) _headers
      } where
          name = ms $ symbolVal (Proxy @name)
-----------------------------------------------------------------------------
instance (KnownSymbol name, HasClient api) => HasClient (QueryFlag name :> api) where
  type ClientType (QueryFlag name :> api) = Bool -> ClientType api
  toClientInternal _ req@Request{..} hasFlag =
    toClientInternal (Proxy @api) req {
      _flags = _flags ++ [ name | hasFlag ]
    } where
        name = ms $ symbolVal (Proxy @name)
-----------------------------------------------------------------------------
instance HasClient EmptyAPI where
  type ClientType EmptyAPI = IO ()
  toClientInternal _ _ = pure ()
-----------------------------------------------------------------------------
-- | A query parameter with modifiers: a required one takes the value, an optional one takes a 'Maybe'. Other
-- modifiers, such as 'Description', do not change the client.
instance (ToMisoString a, HasClient api, KnownSymbol name, SBoolI (FoldRequired mods)) => HasClient (QueryParam' mods name a :> api) where
  type ClientType (QueryParam' mods name a :> api) = RequiredArgument mods a -> ClientType api
  toClientInternal Proxy request =
    foldRequiredArgument @mods @a (Proxy @mods) withParam (maybe (toClientInternal (Proxy @api) request) withParam)
    where
      name = ms $ symbolVal (Proxy @name)
      withParam :: a -> ClientType api
      withParam param =
        toClientInternal (Proxy @api) request {
          _queryParams = M.insert name (ms param) (_queryParams request)
        }
-----------------------------------------------------------------------------
-- | Documentation only.
instance HasClient api => HasClient (Description desc :> api) where
  type ClientType (Description desc :> api) = ClientType api
  toClientInternal Proxy req = toClientInternal (Proxy @api) req
-----------------------------------------------------------------------------
-- | Documentation only.
instance HasClient api => HasClient (Summary desc :> api) where
  type ClientType (Summary desc :> api) = ClientType api
  toClientInternal Proxy req = toClientInternal (Proxy @api) req
-----------------------------------------------------------------------------
-- | How the fields of a record of routes are made into a client.
data AsMisoClient
-----------------------------------------------------------------------------
instance GenericMode AsMisoClient where
  type AsMisoClient :- api = ClientType api
-----------------------------------------------------------------------------
instance
  ( HasClient (ToServantApi api)
  , GenericServant api AsMisoClient
  , ClientType (ToServantApi api) ~ ToServant api AsMisoClient
  ) => HasClient (NamedRoutes api) where
  type ClientType (NamedRoutes api) = api AsMisoClient
  toClientInternal Proxy req =
    fromServant (toClientInternal (Proxy @(ToServantApi api)) req)
-----------------------------------------------------------------------------
instance (ToMisoString a, HasClient api) => HasClient (Fragment a :> api) where
  type ClientType (Fragment a :> api) = a -> ClientType api
  toClientInternal Proxy req@Request {..} frag =
    toClientInternal (Proxy @api) req {
      _frags = _frags ++ [ms frag]
    }
-----------------------------------------------------------------------------
-- | This response can be 'json', 'text', 'arrayBuffer', 'blob', or 'none'
instance (MimeUnrender t response, ReflectMethod method) => HasClient (Verb method code (t ': ts) response) where
  type ClientType (Verb method code (t ': ts) response)
     = (Response response -> IO ())
    -> (Response MisoString -> IO ())
    -> IO ()
  toClientInternal Proxy req@Request {..} successful errorful = do
    body_ <- sequenceA _reqBody
    fetch (makeFullPath req) method body_ (M.toList (_headers <> acceptHeader))
      successed (onFetchError errorful) (mimeUnrenderType (Proxy @t) (Proxy @response))
        where
          method = ms $ reflectMethod (Proxy @method)
          acceptHeader = M.singleton (ms "Accept") (ms (show (contentType (Proxy @t))))
          successed resp@Response {..} = do
            mimeUnrender (Proxy @t) body >>= \case
              Left errorMessage_ -> do
                errorful resp { errorMessage = Just errorMessage_, body = errorMessage_ }
              Right result ->
                successful $ resp { body = result }
-----------------------------------------------------------------------------
-- | A response that has no body, whatever the content types say, such as a 204. It is not decoded.
instance {-# OVERLAPPING #-} ReflectMethod method => HasClient (Verb method code (t ': ts) NoContent) where
  type ClientType (Verb method code (t ': ts) NoContent)
     = (Response NoContent -> IO ())
    -> (Response MisoString -> IO ())
    -> IO ()
  toClientInternal Proxy req@Request {..} successful errorful = do
    body_ <- sequenceA _reqBody
    fetch (makeFullPath req) method body_ (M.toList (_headers <> acceptHeader))
      (successful . fmap (\() -> NoContent)) (onFetchError errorful) NONE
        where
          method = ms $ reflectMethod (Proxy @method)
          acceptHeader = M.singleton (ms "Accept") (ms "*/*")
-----------------------------------------------------------------------------
-- | A response whose headers a client does not read: the value comes as it does without them.
instance {-# OVERLAPPING #-} (MimeUnrender t response, ReflectMethod method, BuildHeadersTo hs) => HasClient (Verb method code (t ': ts) (Headers hs response)) where
  type ClientType (Verb method code (t ': ts) (Headers hs response))
     = (Response (Headers hs response) -> IO ())
    -> (Response MisoString -> IO ())
    -> IO ()
  toClientInternal Proxy req successful errorful =
    toClientInternal (Proxy @(Verb method code (t ': ts) response)) req
      (successful . fmap (\value -> Headers value (buildHeadersTo [])))
      errorful
-----------------------------------------------------------------------------
instance ReflectMethod method => HasClient (NoContentVerb method) where
  type ClientType (NoContentVerb method)
     = (Response () -> IO ())
    -> (Response MisoString -> IO ())
    -> IO ()
  toClientInternal Proxy req@Request {..} successful errorful = do
    body_ <- sequenceA _reqBody
    fetch (makeFullPath req) method body_ (M.toList (_headers <> acceptHeader))
      successful (onFetchError errorful) NONE
        where
          method = ms $ reflectMethod (Proxy @method)
          acceptHeader = M.singleton (ms "Accept") (ms "*/*")
-----------------------------------------------------------------------------
-- | Convert Miso's raw fetch failure into the public text error callback.
-- A rejected fetch promise can put a JS Error in the body with no errorMessage;
-- a synchronous fetch failure can instead set errorMessage with a null body.
-- Decoding either body directly as text would lose the reason or fail. Prefer
-- errorMessage, then the body's message property, then its string form, with a
-- fallback for null/undefined bodies. Set both text fields so direct callers
-- and compatibility clients see the same diagnostic, while preserving the
-- original status and headers for HTTP/decode error classification.
onFetchError :: (Response MisoString -> IO ()) -> Response JSVal -> IO ()
onFetchError errorful response@Response {..} = do
  message <- case errorMessage of
    Just text -> pure text
    Nothing -> do
      missingBody <- (||) <$> JS.isNull body <*> JS.isUndefined body
      if missingBody
        then pure (ms "Request failed")
        else do
          reason <- JS.getProp (ms "message") body
          missingReason <- (||) <$> JS.isNull reason <*> JS.isUndefined reason
          text <- JS.jsgf (ms "String") (if missingReason then body else reason)
          JS.fromJSValUnchecked text
  errorful response { errorMessage = Just message, body = message }
-----------------------------------------------------------------------------
makeFullPath :: Request -> MisoString
makeFullPath Request {..} = path <> queryParams <> queryFlags <> fragments
  where
    basedUrl
      | _baseUrl == ms "/" = _baseUrl
      | MS.null _baseUrl = ms "/" -- dmj: relative url
      | otherwise = _baseUrl <> ms "/"
    path = basedUrl <> MS.intercalate (ms "/") _paths
    queryParams = MS.concat
      [ ms "?" <>
        MS.intercalate (ms "&")
        [ k <> ms "=" <> v
        | (k,v) <- M.toList _queryParams
        ]
      | M.size _queryParams > 0
      ]
    queryFlags = MS.concat [ ms "?" <> x | x <- _flags ]
    fragments = MS.concat [ ms "#" <> x | x <- _frags ]
-----------------------------------------------------------------------------
-- | Not supported
instance HasClient api => HasClient (Host sym :> api) where
  type ClientType (Host sym :> api) = ClientType api
  toClientInternal Proxy req = toClientInternal (Proxy @api) req
-----------------------------------------------------------------------------
-- | Not supported
instance HasClient api => HasClient (HttpVersion :> api) where
  type ClientType (HttpVersion :> api) = ClientType api
  toClientInternal Proxy req = toClientInternal (Proxy @api) req
-----------------------------------------------------------------------------
-- | Not supported
instance HasClient api => HasClient (DeepQuery sym a :> api) where
  type ClientType (DeepQuery sym a :> api) = ClientType api
  toClientInternal Proxy req = toClientInternal (Proxy @api) req
-----------------------------------------------------------------------------
-- | Not supported
instance HasClient api => HasClient (IsSecure :> api) where
  type ClientType (IsSecure :> api) = ClientType api
  toClientInternal Proxy req = toClientInternal (Proxy @api) req
-----------------------------------------------------------------------------
-- | Not supported
instance HasClient api => HasClient (RemoteHost :> api) where
  type ClientType (RemoteHost :> api) = ClientType api
  toClientInternal Proxy req = toClientInternal (Proxy @api) req
-----------------------------------------------------------------------------
-- | Not supported yet
instance HasClient api => HasClient (CaptureAll sym a :> api) where
  type ClientType (CaptureAll sym a :> api) = ClientType api
  toClientInternal Proxy req = toClientInternal (Proxy @api) req
-----------------------------------------------------------------------------
-- | An access token, as the identity provider gave it.
newtype BearerToken = BearerToken MisoString
-----------------------------------------------------------------------------
-- | A route that servant-auth protects takes the bearer token, which it sends in the @Authorization@ header.
instance HasClient api => HasClient (Auth auths user :> api) where
  type ClientType (Auth auths user :> api) = BearerToken -> ClientType api
  toClientInternal Proxy request (BearerToken token) =
    toClientInternal (Proxy @api) request
      { _headers = M.insert (ms "Authorization") (ms "Bearer " <> token) (_headers request)
      }
-----------------------------------------------------------------------------
