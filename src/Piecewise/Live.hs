{-# LANGUAGE ForeignFunctionInterface #-}
-- | Playing music from GHCi while you change it. Start with @cabal repl tune2@:
--
-- > live 1 tune                          -- loop it in slot 1
-- > live 1 (noteTranspose 5 <$> tune)    -- replace it at a bar line
-- > live 2 p1                            -- layer a second part
-- > stop 2                               -- drop that part at a bar line
-- > hush                                 -- stop everything now
--
-- A background thread mixes the slots and pipes the result to @aplay@.
module Piecewise.Live (live, stop, hush, barLength, mixBar) where

import Control.Concurrent
import Control.Exception
import Control.Monad (unless)
import qualified Data.ByteString.Builder as BB
import qualified Data.IntMap.Strict as Map
import qualified Data.Vector.Unboxed as V
import Foreign.Ptr
import Foreign.StablePtr
import qualified Piecewise.Durations as D
import Piecewise.Music
import Piecewise.Notes
import Piecewise.Render
import Piecewise.VoiceWaves
import System.IO
import System.IO.Unsafe (unsafePerformIO)
import System.Process

type Slots = Map.IntMap Samples

data Player = Player
    { slots  :: MVar Slots        -- ^ what to play from the next bar on
    , aplay  :: ProcessHandle
    , thread :: ThreadId
    }

-- | Loop a passage in a numbered slot, replacing whatever was there. The change
-- is heard at a bar line. The whole passage is rendered first, so if that is
-- slow or fails, what was playing carries on.
--
-- All slots share one clock, which starts when the first one does. A loop is
-- always where it would be had it played from the start, so loops stay in step
-- with each other however often they are replaced.
live :: Int -> Music Note -> IO ()
live slot m = do
    xs <- evaluate (musicToSamples m)
    modifyMVar_ current $ \playing -> do
        running <- maybe (return Nothing) (getProcessExitCode . aplay) playing
        case (playing, running) of
            (Just p, Nothing) -> do
                modifyMVar_ (slots p) (return . Map.insert slot xs)
                return playing
            _ -> Just <$> start (Map.singleton slot xs)

-- | Empty a slot at a bar line. The clock keeps running.
stop :: Int -> IO ()
stop slot = withMVar current $
    mapM_ $ \p -> modifyMVar_ (slots p) (return . Map.delete slot)

-- | Stop everything at once. The next 'live' starts from the beginning.
hush :: IO ()
hush = modifyMVar_ current $ \playing -> do
    mapM_ shut playing
    return Nothing
    where
        -- Ending aplay first also frees the thread if it is blocked writing
        shut p = do
            terminateProcess (aplay p)
            killThread (thread p)
            _ <- waitForProcess (aplay p)
            return ()

start :: Slots -> IO Player
start initial = do
    (Just pipe, _, _, process) <- createProcess (proc "aplay" args)
        { std_in = CreatePipe
        , create_group = True     -- so that Ctrl-C at the prompt leaves it alone
        }
    hSetBinaryMode pipe True
    hSetBuffering pipe (BlockBuffering Nothing)
    var <- newMVar initial
    tid <- forkIO $ (playFrom pipe var 0 `catch` lost) `finally` close pipe
    return Player { slots = var, aplay = process, thread = tid }
    where
        args = ["-q", "-t", "raw", "-f", "S32_LE", "-c", "1", "-r", show sampleRate]
        close pipe = hClose pipe `catch` \e -> const (return ()) (e :: IOException)
        -- The pipe also breaks when hush ends aplay, which needs no message
        lost e = do
            me <- myThreadId
            playing <- readMVar current
            unless (fmap thread playing /= Just me) $ hPutStrLn stderr $
                "Piecewise: aplay stopped, so nothing is playing (" ++ show (e :: IOException) ++ ")"

-- | Write one bar at a time. The pipe holds less than a bar, so each write
-- waits for aplay, and that is what keeps this in time.
playFrom :: Handle -> MVar Slots -> Int -> IO ()
playFrom pipe var t = do
    now <- readMVar var
    BB.hPutBuilder pipe $ pcm $ mixBar t $ Map.elems now
    hFlush pipe
    playFrom pipe var (t + barLength)

-- | Samples in a bar of four beats
barLength :: Int
barLength = sampleCount D.n1

-- | The bar starting at sample @t@ of the clock, with every loop repeating
-- since sample 0.
mixBar :: Int -> [Samples] -> Samples
mixBar t loops = V.map limit $ foldr (V.zipWith (+) . section) silent loops
    where
        silent = V.replicate barLength 0
        section xs
            | V.null xs = silent
            | otherwise = V.generate barLength $ \i -> xs V.! ((t + i) `mod` V.length xs)

-- | Leave quiet samples alone and bend louder ones towards full scale, so that
-- adding slots does not clip, or change the volume of the others.
limit :: Double -> Double
limit x
    | abs x <= knee = x
    | otherwise     = signum x * (knee + room * tanh ((abs x - knee) / room))
    where
        knee = 0.8
        room = 1 - knee

-- | The player, if there is one. It has to be found again after @:reload@, when
-- GHCi may reset this variable, so the real reference is kept in C.
--
-- That is safe because GHCi loads the library compiled and never replaces it.
-- In @cabal repl piecewise@ it would be replaced, so after changing 'Player'
-- there, restart GHCi rather than reloading.
current :: MVar (Maybe Player)
current = unsafePerformIO $ do
    saved <- loadPtr
    if saved /= nullPtr
        then deRefStablePtr (castPtrToStablePtr saved)
        else do
            var <- newMVar Nothing
            newStablePtr var >>= savePtr . castStablePtrToPtr
            return var
{-# NOINLINE current #-}

foreign import ccall unsafe "piecewise_load" loadPtr :: IO (Ptr ())
foreign import ccall unsafe "piecewise_save" savePtr :: Ptr () -> IO ()
