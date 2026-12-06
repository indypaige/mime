module Data.Mime where

import qualified Data.Text.Encoding as Encoding
import qualified Data.ByteString as ByteString
import Data.ByteString.Internal (c2w)
import Data.ByteString (ByteString)
import qualified Data.Text as Text
import Prelude hiding (takeWhile)
import Control.Applicative
import Text.IParse.Cursor
import Text.IParse.QCont
import Data.Text (Text)
import Text.IParse.Diag
import Text.IParse.Span
import Text.IParse.Cut
import Data.Char (ord)
import Control.Monad
import Data.Functor
import Text.IParse
import Data.Word

type Parser k a = IParse' k Failure (Cursor ByteString) a

data Content = Content
  { contentSubtype :: ByteString
  , contentParams  :: [(ByteString, ByteString)]
  , contentType    :: Type
  }
  deriving ( Show
           , Ord
           , Eq
           )

data Type
  = CompositeType Composite
  | DiscreteType Discrete
  deriving ( Show
           , Ord
           , Eq
           )

data Composite
  = CompositeExt ByteString
  | CompositeMultipart
  | CompositeMessage
  deriving ( Show
           , Ord
           , Eq
           )

data Discrete
  = DiscreteExt ByteString
  | DiscreteApplication
  | DiscreteImage
  | DiscreteAudio
  | DiscreteText
  deriving ( Show
           , Ord
           , Eq
           )

text' :: String -> Parser k ByteString
text' = fmap ByteString.pack . traverse char'

char' :: Char -> Parser k Word8
char' c = satisfy \w -> toLower w == toLower (c2w c)
  where
    toLower w
      | w >= 0x41 && w <= 0x5a = w + 0x20
      | otherwise              = w

char :: Char -> Parser k Word8
char c = satisfy (== c2w c)

number :: Parser k Int
number = foldl' (\n d -> n * 10 + (fromIntegral d - 0x30)) 0 <$> some digit8

digit8 :: Parser k Word8
digit8 = range 0x30 0x39

quotedString :: Parser k ByteString
quotedString = dq *> (ByteString.pack <$> many qcontent) <* dq
  where
    dq = single 0x22
    bs = single 0x5c
    cr = single 0x0d
    lf = single 0x0a
    ch = range 0x00 0x7f

    foldedWhitespace = cr *> lf *> whitespace

    quotedPair = bs >> ch

    whitespace = single 0x20 <|> single 0x09

    qcontent   = quotedPair <|> foldedWhitespace <|> qtext

    qtext      = msum [ range 0x00 0x0c
                      , range 0x0e 0x21
                      , range 0x23 0x5b
                      , range 0x5d 0x7f
                      ]

mimeToken :: Parser k ByteString
mimeToken = ByteString.pack <$> takeWhile1 isToken
  where
    isToken w = w > 32 && w < 127 && w `notElem` tspecials
    tspecials = map (fromIntegral . fromEnum) "()<>@,;:\\\"/[]?={} \t"

value :: Parser k ByteString
value = mimeToken <|> quotedString

discreteType :: Parser k Discrete
discreteType = msum [ DiscreteText <$ text' "text"
                    , DiscreteAudio <$ text' "audio"
                    , DiscreteImage <$ text' "image"
                    , DiscreteApplication <$ text' "application"
                    , DiscreteExt <$> mimeToken
                    ]

compositeType :: Parser k Composite
compositeType = msum [ CompositeMultipart <$ text' "multipart"
                     , CompositeMessage <$ text' "message"
                     , CompositeExt <$> mimeToken
                     ]

parameter :: Parser k (ByteString, ByteString)
parameter = (,) <$> mimeToken <* char '=' <*> value

type' :: Parser k Type
type' = DiscreteType <$> discreteType
    <|> CompositeType <$> compositeType

mimeType :: Parser k Content
mimeType = do
  contentType <- type'
  char '/'

  contentSubtype <- mimeToken
  contentParams  <- many (char ';' >> parameter)

  pure $ Content { contentSubtype
                 , contentParams
                 , contentType
                 }
