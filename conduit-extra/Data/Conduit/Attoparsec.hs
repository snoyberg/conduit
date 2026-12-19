{-# LANGUAGE BangPatterns       #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE FlexibleContexts   #-}
{-# LANGUAGE RankNTypes         #-}

-- |
-- Copyright: 2011 Michael Snoyman, 2010 John Millikin
-- License: MIT
--
-- Consume attoparsec parsers via conduit.
--
-- This code was taken from attoparsec-enumerator and adapted for conduits.
module Data.Conduit.Attoparsec
    ( -- * Sink
      sinkParser
    , sinkParserEither
      -- * Conduit
    , conduitParser
    , conduitParserEither

      -- * Types
    , ParseError (..)
    , Position (..)
    , PositionRange (..)
      -- * Classes
    , AttoparsecInput
    ) where

import           Control.Exception          (Exception)
import           Control.Monad              (unless)
import qualified Data.ByteString            as B
import qualified Data.Text                  as T
import qualified Data.Text.Internal         as TI
import           Data.Typeable              (Typeable)
import           Prelude                    hiding (lines)

import qualified Data.Attoparsec.ByteString
import qualified Data.Attoparsec.Text
import qualified Data.Attoparsec.Types      as A
import           Data.Conduit
import Control.Monad.Trans.Resource (MonadThrow, throwM)

-- | The context and message from a 'A.Fail' value.
data ParseError = ParseError
    { errorContexts :: [String]
    , errorMessage  :: String
    , errorPosition :: Position
    } | DivergentParser
    deriving (Show, Typeable)

instance Exception ParseError

data Position = Position
    { posLine :: {-# UNPACK #-} !Int
    , posCol  :: {-# UNPACK #-} !Int
    , posOffset :: {-# UNPACK #-} !Int
    -- ^ @since 1.2.0
    }
    deriving (Eq, Ord)

instance Show Position where
    show (Position l c off) = show l ++ ':' : show c ++ " (" ++ show off ++ ")"

data PositionRange = PositionRange
    { posRangeStart :: {-# UNPACK #-} !Position
    , posRangeEnd   :: {-# UNPACK #-} !Position
    }
    deriving (Eq, Ord)

instance Show PositionRange where
    show (PositionRange s e) = show s ++ '-' : show e

-- | A class of types which may be consumed by an Attoparsec parser.
class AttoparsecInput a where
    parseA :: A.Parser a b -> a -> A.IResult a b
    feedA :: A.IResult a b -> a -> A.IResult a b
    empty :: a
    isNull :: a -> Bool
    getLinesCols :: a -> Position

    -- | Length of the input, in the units used by 'takeA'.
    lengthA :: a -> Int

    -- | The first @n@ units of the input.
    takeA :: Int -> a -> a

instance AttoparsecInput B.ByteString where
    parseA = Data.Attoparsec.ByteString.parse
    feedA = Data.Attoparsec.ByteString.feed
    empty = B.empty
    isNull = B.null
    getLinesCols = B.foldl' f (Position 0 0 0)
      where
        f (Position l c o) ch
          | ch == 10 = Position (l + 1) 0 (o + 1)
          | otherwise = Position l (c + 1) (o + 1)
    lengthA = B.length
    takeA = B.take

instance AttoparsecInput T.Text where
    parseA = Data.Attoparsec.Text.parse
    feedA = Data.Attoparsec.Text.feed
    empty = T.empty
    isNull = T.null
    getLinesCols = T.foldl' f (Position 0 0 0)
      where
        f (Position l c o) ch
          | ch == '\n' = Position (l + 1) 0 (o + 1)
          | otherwise = Position l (c + 1) (o + 1)
    -- Code units of the underlying array, not characters: both are O(1)
    -- and only ever used together.
    lengthA (TI.Text _ _ len) = len
    takeA n (TI.Text arr off _) = TI.text arr off n

-- | Convert an Attoparsec 'A.Parser' into a 'Sink'. The parser will
-- be streamed bytes until it returns 'A.Done' or 'A.Fail'.
--
-- If parsing fails, a 'ParseError' will be thrown with 'throwM'.
--
-- Since 0.5.0
sinkParser :: (AttoparsecInput a, MonadThrow m) => A.Parser a b -> ConduitT a o m b
sinkParser = fmap snd . sinkParserPosErr (Position 1 1 0)

-- | Same as 'sinkParser', but we return an 'Either' type instead
-- of raising an exception.
--
-- Since 1.1.5
sinkParserEither :: (AttoparsecInput a, Monad m) => A.Parser a b -> ConduitT a o m (Either ParseError b)
sinkParserEither = (fmap.fmap) snd . sinkParserPos (Position 1 1 0)


-- | Consume a stream of parsed tokens, returning both the token and
-- the position it appears at. This function will raise a 'ParseError'
-- on bad input.
--
-- Since 0.5.0
conduitParser :: (AttoparsecInput a, MonadThrow m) => A.Parser a b -> ConduitT a (PositionRange, b) m ()
conduitParser = parseLoop throwM (\r x -> (r, x))
{-# SPECIALIZE conduitParser
                   :: MonadThrow m
                   => A.Parser T.Text b
                   -> ConduitT T.Text (PositionRange, b) m () #-}
{-# SPECIALIZE conduitParser
                   :: MonadThrow m
                   => A.Parser B.ByteString b
                   -> ConduitT B.ByteString (PositionRange, b) m () #-}



-- | Same as 'conduitParser', but we return an 'Either' type instead
-- of raising an exception.
conduitParserEither
    :: (Monad m, AttoparsecInput a)
    => A.Parser a b
    -> ConduitT a (Either ParseError (PositionRange, b)) m ()
conduitParserEither = parseLoop (yield . Left) (\r x -> Right (r, x))
{-# SPECIALIZE conduitParserEither
                   :: Monad m
                   => A.Parser T.Text b
                   -> ConduitT T.Text (Either ParseError (PositionRange, b)) m () #-}
{-# SPECIALIZE conduitParserEither
                   :: Monad m
                   => A.Parser B.ByteString b
                   -> ConduitT B.ByteString (Either ParseError (PositionRange, b)) m () #-}




-- | Run a parser repeatedly over a stream, as 'conduitParser' and
-- 'conduitParserEither' do.
--
-- When a parse ends inside a chunk, the next parse starts on the rest of
-- that chunk directly, rather than pushing it back with 'leftover' and
-- awaiting it again.
parseLoop
    :: (AttoparsecInput a, Monad m)
    => (ParseError -> ConduitT a o m ())
    -> (PositionRange -> b -> o)
    -> A.Parser a b
    -> ConduitT a o m ()
parseLoop onError out parser = next (Position 1 1 0)
  where
    -- Wait for input to start the next parse at @pos@.
    next !pos = await >>= maybe (return ()) (start pos)

    start !pos c = step pos [(c, pos)] (parseA parser c)

    -- Continue the parse that started at @pos@. @fed@ holds the chunks
    -- given to the parser so far, most recent first, each with the
    -- position where it starts.
    step !pos fed res = case res of
        A.Done lo x -> do
            let !pos' = endPos pos fed lo
            yield $! out (PositionRange pos pos') x
            if isNull lo then next pos' else start pos' lo
        A.Fail rest contexts msg ->
            onError $! ParseError contexts msg (endPos pos fed rest)
        A.Partial k -> await >>= maybe (close pos fed (feedA res empty)) push
          where
            push c
                | isNull c  = step pos fed res
                | otherwise = step pos ((c, chunkEnd fed) : fed) (k c)

    -- The input has ended, and the parser has been told so.
    close !pos fed res = case res of
        A.Done lo x -> do
            let !pos' = endPos pos fed lo
            yield $! out (PositionRange pos pos') x
            unless (isNull lo) $
                close pos' [(lo, pos')] (feedA (parseA parser lo) empty)
        A.Fail rest contexts msg ->
            onError $! ParseError contexts msg (endPos pos fed rest)
        A.Partial _ -> onError DivergentParser

    chunkEnd ((c, p) : _) = addLinesCols c p
    chunkEnd []           = Position 1 1 0
{-# INLINE parseLoop #-}

-- | The position after the consumed input: the chunks fed, minus the
-- unconsumed rest. The rest can reach back past the last chunk, when
-- the parser looked ahead across a chunk boundary and then backtracked.
-- @pos0@ is where the input started.
endPos :: AttoparsecInput a => Position -> [(a, Position)] -> a -> Position
endPos pos0 fed0 rest = dropEnd fed0 (lengthA rest)
  where
    dropEnd [] _ = pos0
    dropEnd ((c, pos) : older) n
        | n <= len  = addLinesCols (takeA (len - n) c) pos
        | otherwise = dropEnd older (n - len)
      where
        len = lengthA c
{-# INLINE endPos #-}

addLinesCols :: AttoparsecInput a => a -> Position -> Position
addLinesCols x (Position lines cols off) =
    lines' `seq` cols' `seq` off' `seq` Position lines' cols' off'
  where
    Position dlines dcols doff = getLinesCols x
    lines' = lines + dlines
    cols' = (if dlines > 0 then 1 else cols) + dcols
    off' = off + doff
{-# INLINE addLinesCols #-}

sinkParserPosErr
    :: (AttoparsecInput a, MonadThrow m)
    => Position
    -> A.Parser a b
    -> ConduitT a o m (Position, b)
sinkParserPosErr pos0 p = sinkParserPos pos0 p >>= f
    where
      f (Left e) = throwM e
      f (Right a) = return a
{-# INLINE sinkParserPosErr #-}


sinkParserPos
    :: (AttoparsecInput a, Monad m)
    => Position
    -> A.Parser a b
    -> ConduitT a o m (Either ParseError (Position, b))
sinkParserPos pos0 p = sink [] pos0 (parseA p)
  where
    -- @fed@ holds the chunks given to the parser so far, most recent
    -- first, each with the position where it starts. @pos@ is where the
    -- next chunk starts.
    sink fed pos parser = await >>= maybe close push
      where
        push c
            | isNull c  = sink fed pos parser
            | otherwise = go False ((c, pos) : fed) $ parser c

        close = go True fed (feedA (parser empty) empty)

    go _ fed (A.Done lo x) = do
        let pos' = endPos pos0 fed lo
        unless (isNull lo) $ leftover lo
        pos' `seq` return $! Right (pos', x)
    go _ fed (A.Fail rest contexts msg) =
        let pos' = endPos pos0 fed rest
         in pos' `seq` return $! Left (ParseError contexts msg pos')
    go end fed (A.Partial parser')
        | end       = return $! Left DivergentParser
        | otherwise = pos' `seq` sink fed pos' parser'
      where
        pos' = case fed of
            (c, pos) : _ -> addLinesCols c pos
            []           -> pos0
{-# INLINE sinkParserPos #-}
