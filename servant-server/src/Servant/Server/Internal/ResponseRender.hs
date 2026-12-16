{-# LANGUAGE EmptyCase #-}

module Servant.Server.Internal.ResponseRender where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.SOP
import Data.Sequence ((<|))
import qualified Data.Sequence as Seq
import Data.Typeable
import qualified Network.HTTP.Media as M
import Network.HTTP.Types (Header, Status, hContentType)
import qualified Network.Wai as Wai
import Servant.API.ContentTypes
  ( Accept
  , AcceptHeader (..)
  , AllMimeRender
  , MimeRender
  , allMimeRender
  , contentType
  , mimeRender
  )
import Servant.API.MultiVerb
import Servant.API.Status
import Servant.API.Stream (SourceIO)
import Servant.API.UVerb.Union
import Servant.Types.Internal.Response
import qualified Servant.Types.SourceT as S

class Typeable a => IsWaiBody a where
  responseToWai :: InternalResponse a -> Wai.Response

instance IsWaiBody BSL.ByteString where
  responseToWai r =
    Wai.responseLBS
      (statusCode r)
      (toList (headers r))
      (responseBody r)

instance IsWaiBody () where
  responseToWai r =
    Wai.responseLBS
      (statusCode r)
      (toList (headers r))
      mempty

instance IsWaiBody (SourceIO ByteString) where
  responseToWai r =
    Wai.responseStream
      (statusCode r)
      (toList (headers r))
      $ \output flush -> do
        S.foreach
          (const (pure ()))
          (\chunk -> output (BB.byteString chunk) *> flush)
          (responseBody r)

data SomeResponse = forall a. IsWaiBody a => SomeResponse (InternalResponse a)

class ResponseListRender cs as where
  responseListRender
    :: AcceptHeader
    -> Union (ResponseTypes as)
    -> Maybe SomeResponse
  responseListStatuses :: [Status]

instance ResponseListRender cs '[] where
  responseListRender _ x = case x of {}
  responseListStatuses = []

class IsWaiBody (ResponseBody a) => ResponseRender cs a where
  responseRender
    :: AcceptHeader
    -> ResponseType a
    -> Maybe (InternalResponse (ResponseBody a))

instance
  ( KnownStatus (ResponseStatus a)
  , ResponseListRender cs as
  , ResponseRender cs a
  )
  => ResponseListRender cs (a ': as)
  where
  responseListRender acc (Z (I x)) = fmap SomeResponse (responseRender @cs @a acc x)
  responseListRender acc (S x) = responseListRender @cs @as acc x

  responseListStatuses = statusVal (Proxy @(ResponseStatus a)) : responseListStatuses @cs @as

instance
  ( AsHeaders xs (ResponseType r) a
  , ResponseRender cs r
  , ServantHeaders hs xs
  )
  => ResponseRender cs (WithHeaders hs a r)
  where
  responseRender acc x = addHeaders <$> responseRender @cs @r acc y
    where
      (hs, y) = toHeaders @xs x
      -- Content-Type is a singleton field. When rendering the body set one
      -- (negotiated from the content types in the API type), a Content-Type
      -- provided by the handler is dropped. When it did not (e.g. 'RespondEmpty'),
      -- the handler's Content-Type is kept, as it was before.
      addHeaders r =
        let hasContentType = any ((== hContentType) . fst) (headers r)
            keep
              | hasContentType = (/= hContentType) . fst
              | otherwise = const True
         in r
              { headers = headers r <> Seq.fromList (filter keep (constructHeaders @hs hs))
              }

instance
  ( KnownStatus s
  , MimeRender ct a
  )
  => ResponseRender cs (RespondAs (ct :: Type) s desc a)
  where
  responseRender _ x =
    pure . addContentType @ct $
      InternalResponse
        { statusCode = statusVal (Proxy @s)
        , responseBody = mimeRender (Proxy @ct) x
        , headers = mempty
        }

instance KnownStatus s => ResponseRender cs (RespondAs '() s desc ()) where
  responseRender _ _ =
    pure $
      InternalResponse
        { statusCode = statusVal (Proxy @s)
        , responseBody = ()
        , headers = mempty
        }

instance
  (Accept ct, KnownStatus s)
  => ResponseRender cs (RespondStreaming s desc framing ct)
  where
  responseRender _ x =
    pure . addContentType @ct $
      InternalResponse
        { statusCode = statusVal (Proxy @s)
        , responseBody = x
        , headers = mempty
        }

instance
  (AllMimeRender cs a, KnownStatus s)
  => ResponseRender cs (Respond s desc a)
  where
  -- Note: here it seems like we are rendering for all possible content types,
  -- only to choose the correct one afterwards. However, render results besides the
  -- one picked by 'M.mapAcceptMedia' are not evaluated, and therefore nor are the
  -- corresponding rendering functions.
  responseRender (AcceptHeader acc) x =
    M.mapAcceptMedia (map (uncurry mkRenderOutput) (allMimeRender (Proxy @cs) x)) acc
    where
      mkRenderOutput :: M.MediaType -> BSL.ByteString -> (M.MediaType, InternalResponse BSL.ByteString)
      mkRenderOutput c body =
        (c,) . addContentType' c $
          InternalResponse
            { statusCode = statusVal (Proxy @s)
            , responseBody = body
            , headers = mempty
            }

addContentType :: forall ct a. Accept ct => InternalResponse a -> InternalResponse a
addContentType = addContentType' (contentType (Proxy @ct))

addContentType' :: M.MediaType -> InternalResponse a -> InternalResponse a
addContentType' c r = r{headers = (hContentType, M.renderHeader c) <| headers r}

-- | Add a @Content-Type@ header with the given value to a list of response
-- headers, removing any @Content-Type@ header already in the list.
--
-- @Content-Type@ is a singleton field (RFC 9110, section 8.3). The value
-- negotiated from the content types in the endpoint's type is the one that
-- is sent; a @Content-Type@ set by the handler (e.g. with
-- @addHeader \@"Content-Type"@) is dropped. To change the content type, change
-- it in the API type instead.
withContentType :: ByteString -> [Header] -> [Header]
withContentType ct hs = (hContentType, ct) : filter ((/= hContentType) . fst) hs

setEmptyBody :: SomeResponse -> SomeResponse
setEmptyBody (SomeResponse r) = SomeResponse (go r)
  where
    go :: InternalResponse a -> InternalResponse BSL.ByteString
    go InternalResponse{..} = InternalResponse{responseBody = mempty, ..}

someResponseToWai :: SomeResponse -> Wai.Response
someResponseToWai (SomeResponse r) = responseToWai r
