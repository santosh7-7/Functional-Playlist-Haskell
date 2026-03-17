module Main where

import Data.List   (sortBy)
import Data.Ord    (comparing, Down(..))
import Data.Map    (Map)
import qualified Data.Map as Map
import System.IO   (hSetBuffering, stdout, BufferMode(..))
import System.Random (randomRIO)

data Genre = Melody | Pop | HipHop | Sad | Dance
  deriving (Show, Eq, Ord, Read, Enum, Bounded)

data Song = Song
  { songId   :: Int
  , title    :: String
  , artist   :: String
  , genre    :: Genre
  , duration :: Int
  , rating   :: Int
  } deriving (Show, Eq)

data Playlist = Playlist
  { playlistName :: String
  , songs        :: [Song]
  } deriving (Show)

separator :: String
separator = replicate 65 '-'

fmtDuration :: Int -> String
fmtDuration secs =
  let m = secs `div` 60
      s = secs `mod` 60
  in show m ++ ":" ++ (if s < 10 then "0" else "") ++ show s

stars :: Int -> String
stars n = replicate n '*' ++ replicate (5 - n) '-'

printSong :: Int -> Song -> IO ()
printSong idx s = do
  putStrLn $ "  " ++ show idx ++ ". [" ++ show (songId s) ++ "] "
             ++ title s ++ " - " ++ artist s
  putStrLn $ "     Genre: " ++ show (genre s)
             ++ "  |  Duration: " ++ fmtDuration (duration s)
             ++ "  |  Rating: " ++ stars (rating s)

printPlaylist :: Playlist -> IO ()
printPlaylist pl = do
  putStrLn separator
  putStrLn $ "  Playlist : " ++ playlistName pl
  putStrLn $ "  Songs    : " ++ show (length (songs pl))
  putStrLn $ "  Total    : " ++ fmtDuration (totalDuration pl)
  putStrLn separator
  if null (songs pl)
    then putStrLn "  (empty playlist)"
    else mapM_ (uncurry printSong) (zip [1..] (songs pl))
  putStrLn separator

addSong :: Playlist -> Song -> Playlist
addSong pl s = pl { songs = songs pl ++ [s] }

removeSong :: Playlist -> Int -> Playlist
removeSong pl sid = pl { songs = filter (\s -> songId s /= sid) (songs pl) }

nextSongId :: Playlist -> Int
nextSongId pl
  | null (songs pl) = 1
  | otherwise       = maximum (map songId (songs pl)) + 1

totalDuration :: Playlist -> Int
totalDuration = sum . map duration . songs

filterByGenre :: Genre -> [Song] -> [Song]
filterByGenre g = filter ((== g) . genre)

recommendByGenre :: Playlist -> Genre -> [Song]
recommendByGenre pl g = filterByGenre g (songs pl)

groupByGenre :: [Song] -> Map Genre [Song]
groupByGenre = foldr (\s m -> Map.insertWith (++) (genre s) [s] m) Map.empty

averageRating :: [Song] -> Double
averageRating [] = 0.0
averageRating ss = fromIntegral (sum (map rating ss)) / fromIntegral (length ss)

topRated :: Int -> Playlist -> [Song]
topRated n pl = take n . sortBy (comparing (Down . rating)) $ songs pl

genreSummary :: Playlist -> [(Genre, Int)]
genreSummary pl =
  sortBy (comparing (Down . snd))
  . Map.toList
  . Map.map length
  $ groupByGenre (songs pl)

shuffle :: [a] -> IO [a]
shuffle [] = return []
shuffle xs = do
  i <- randomRIO (0, length xs - 1)
  let (before, x:after) = splitAt i xs
  rest <- shuffle (before ++ after)
  return (x : rest)

shufflePlaylist :: Playlist -> IO Playlist
shufflePlaylist pl = do
  shuffled <- shuffle (songs pl)
  return pl { songs = shuffled }

sampleSongs :: [Song]
sampleSongs =
  [ Song 1 "Murari Vaa"            "Sri Krishna"    Melody  272 5
  , Song 2 "Inkem Inkem Kaavaale"  "Sid Sriram"     Melody  278 5
  , Song 3 "Yamaho Yama"           "Ram Miryala"    HipHop  198 4
  , Song 4 "Nee Gunde Lona"        "Sai Abhyankkar" Sad     261 5
  , Song 5 "Kanukulla"             "Sai Abhyankkar" Sad     255 5
  ]

initialPlaylist :: Playlist
initialPlaylist = Playlist "My Playlist" sampleSongs

prompt :: String -> IO String
prompt msg = putStr msg >> getLine

readGenre :: IO (Maybe Genre)
readGenre = do
  putStrLn "  Genres: Melody | Pop | HipHop | Sad | Dance"
  g <- prompt "  Enter genre: "
  case g of
    "Melody" -> return (Just Melody)
    "Pop"    -> return (Just Pop)
    "HipHop" -> return (Just HipHop)
    "Sad"    -> return (Just Sad)
    "Dance"  -> return (Just Dance)
    _        -> return Nothing

handleAdd :: Playlist -> IO Playlist
handleAdd pl = do
  putStrLn "\n  --- Add New Song ---"
  t  <- prompt "  Title   : "
  a  <- prompt "  Artist  : "
  mg <- readGenre
  d  <- prompt "  Duration (seconds): "
  r  <- prompt "  Rating (1-5): "
  let g   = maybe Melody id mg
      sid = nextSongId pl
      dur = case reads d of { [(n,"")] | n > 0 -> n; _ -> 180 }
      rat = case reads r of { [(n,"")] | n >= 1 && n <= 5 -> n; _ -> 3 }
      s   = Song sid t a g dur rat
      pl' = addSong pl s
  putStrLn $ "  [+] Added \"" ++ t ++ "\" (ID: " ++ show sid ++ ")"
  return pl'

handleRemove :: Playlist -> IO Playlist
handleRemove pl = do
  putStrLn "\n  --- Remove Song ---"
  idStr <- prompt "  Enter Song ID to remove: "
  case reads idStr of
    [(sid,"")] ->
      if any (\s -> songId s == sid) (songs pl)
        then do
          let pl' = removeSong pl sid
          putStrLn "  [-] Song removed."
          return pl'
        else putStrLn "  [!] No song with that ID." >> return pl
    _ -> putStrLn "  [!] Invalid ID." >> return pl

handleShuffle :: Playlist -> IO Playlist
handleShuffle pl = do
  putStrLn "\n  [~] Shuffling playlist..."
  pl' <- shufflePlaylist pl
  putStrLn "  [~] Shuffled! New order:"
  printPlaylist pl'
  return pl'

handleRecommend :: Playlist -> IO ()
handleRecommend pl = do
  putStrLn "\n  --- Recommend by Genre ---"
  mg <- readGenre
  case mg of
    Nothing -> putStrLn "  [!] Unknown genre."
    Just g  -> do
      let recs = recommendByGenre pl g
      if null recs
        then putStrLn $ "  No songs found in genre: " ++ show g
        else do
          putStrLn $ "\n  Songs in genre [" ++ show g ++ "]:"
          mapM_ (uncurry printSong) (zip [1..] recs)

handleStats :: Playlist -> IO ()
handleStats pl = do
  putStrLn "\n  --- Playlist Statistics ---"
  putStrLn $ "  Total songs    : " ++ show (length (songs pl))
  putStrLn $ "  Total duration : " ++ fmtDuration (totalDuration pl)
  putStrLn $ "  Avg rating     : " ++ show (round2 (averageRating (songs pl)))
  putStrLn "\n  Genre breakdown:"
  mapM_ (\(g,n) -> putStrLn $ "    " ++ show g ++ ": " ++ show n ++ " song(s)") (genreSummary pl)
  putStrLn "\n  Top 3 rated songs:"
  mapM_ (uncurry printSong) (zip [1..] (topRated 3 pl))
  where
    round2 x = fromIntegral (round (x * 100) :: Int) / 100.0 :: Double

printMenu :: IO ()
printMenu = do
  putStrLn "\n=============================================="
  putStrLn "      MUSIC PLAYLIST MANAGER"
  putStrLn "=============================================="
  putStrLn "  1. View Playlist"
  putStrLn "  2. Add Song"
  putStrLn "  3. Remove Song"
  putStrLn "  4. Shuffle Playlist"
  putStrLn "  5. Recommend by Genre"
  putStrLn "  6. Playlist Statistics"
  putStrLn "  7. Exit"
  putStrLn "----------------------------------------------"

mainLoop :: Playlist -> IO ()
mainLoop pl = do
  printMenu
  choice <- prompt "  Enter choice: "
  case choice of
    "1" -> printPlaylist pl      >> mainLoop pl
    "2" -> handleAdd pl          >>= mainLoop
    "3" -> handleRemove pl       >>= mainLoop
    "4" -> handleShuffle pl      >>= mainLoop
    "5" -> handleRecommend pl    >> mainLoop pl
    "6" -> handleStats pl        >> mainLoop pl
    "7" -> putStrLn "\n  Goodbye! Keep listening.\n"
    _   -> putStrLn "  [!] Invalid option." >> mainLoop pl

main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  putStrLn "\n  Loading Music Playlist Manager..."
  putStrLn $ "  " ++ show (length sampleSongs) ++ " songs pre-loaded.\n"
  mainLoop initialPlaylist
