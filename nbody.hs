{-# LANGUAGE RecordWildCards #-}
import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game
import Data.Maybe
import Data.List

-- DEFINES
windowSize :: (Int, Int)
windowSize = (1200, 900)

-- PRECIZNA KALIBRACIJA: 1s = 1 dan
gConst :: Float
gConst = 0.02398

mSun :: Float
mSun = 333000.0

maxTrailLength :: Int
maxTrailLength = 500

softeningEpsilon :: Float
softeningEpsilon = 5.0

explosionForce :: Float
explosionForce = 50000.0

-- NASA STYLE NAMES FOR NEW PLANETS
nasaNames :: [String]
nasaNames = 
  [ "Kepler-186f", "Proxima b", "TRAPPIST-1e", "Gliese 581g", "TOI-700d"
  , "LHS 1140b", "K2-18b", "HD 209458b", "WASP-121b", "55 Cancri e"
  , "OGLE-2005-BLG-390Lb", "GJ 1214b", "HD 189733b", "PSR B1257+12 B"
  , "Wolf 1061c", "Ross 128b", "Luyten b", "Teegarden b", "Kapteyn b"
  , "Tau Ceti e", "Epsilon Eridani b", "Fomalhaut b", "Alpha Centauri Bb"
  ]

-- DATA TYPES
data Body = Body
  { position :: Point,
    velocity :: Vector,
    mass     :: Float,
    color    :: Color,
    trail    :: [Point],
    isSun    :: Bool,
    hasRings :: Bool,
    name     :: String,
    isExploding :: Float
  } deriving (Show, Eq)

data World = World
  { bodies       :: [Body],
    mouseDown    :: Maybe Point,
    mouseCurrent :: Maybe Point,
    draggedBody  :: Maybe Int,
    cameraZoom   :: Float,
    cameraOffset :: Point,
    colorIndex   :: Int,
    screenSize   :: (Int, Int),
    timeScale    :: Float,
    totalDays    :: Float,
    keysPressed  :: [Char],
    mouseDownTime :: Float,
    explosionPos  :: Maybe (Point, Float)
  } deriving (Show)

palette :: [Color]
palette = [magenta, cyan, chartreuse, orange, rose, azure, violet, aquamarine]

-- PHYSICS
magnitude :: Vector -> Float
magnitude (x, y) = sqrt (x^2 + y^2)

normalize :: Vector -> Vector
normalize v@(x, y)
  | mag < 1e-6 = (0, 0)
  | otherwise = (x / mag, y / mag)
  where mag = magnitude v

addV :: Vector -> Vector -> Vector
addV (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

mulV :: Float -> Vector -> Vector
mulV s (x, y) = (s * x, s * y)

distanceVector :: Point -> Point -> Vector
distanceVector (x1, y1) (x2, y2) = (x2 - x1, y2 - y1)

gravitationalForce :: Body -> Body -> Vector
gravitationalForce b1 b2
  | distSquared < 1.0 = (0, 0)
  | otherwise = mulV forceMagnitude normalizedVec
  where
    distVec = distanceVector (position b1) (position b2)
    distSquared = fst distVec ** 2 + snd distVec ** 2
    forceMagnitude = gConst * (mass b1 * mass b2) / (distSquared + softeningEpsilon ** 2)
    normalizedVec = normalize distVec

physicsStep :: Float -> [Body] -> [Body]
physicsStep dt bodies = [updateSingleBody dt bodies i b | (i, b) <- zip [0..] bodies]
  where
    updateSingleBody dt allBodies idx body@Body{..} = body
      { position = addV position (mulV dt newVelocity),
        velocity = newVelocity
      }
      where
        otherBodies = [b | (i, b) <- zip [0..] allBodies, i /= idx]
        force = foldl addV (0, 0) (map (gravitationalForce body) otherBodies)
        acceleration = mulV (1.0 / mass) force
        newVelocity = addV velocity (mulV dt acceleration)

-- CALENDAR
formatDate :: Float -> String
formatDate totalDays = 
  let startDay = 30; startMonth = 12; startYear = 2025
      calcDate d m y
        | d <= daysInMonth m y = (d, m, y)
        | m == 12 = calcDate (d - daysInMonth m y) 1 (y + 1)
        | otherwise = calcDate (d - daysInMonth m y) (m + 1) y
      (d, m, y) = calcDate (floor totalDays + startDay) startMonth startYear
      monthNames = ["Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]
  in "Date: " ++ show d ++ ". " ++ (monthNames !! (m-1)) ++ " " ++ show y ++ "."
  where
    isLeapYear y = (y `mod` 4 == 0 && y `mod` 100 /= 0) || (y `mod` 400 == 0)
    daysInMonth m y = case m of { 2 -> if isLeapYear y then 29 else 28; 4 -> 30; 6 -> 30; 9 -> 30; 11 -> 30; _ -> 31 }

-- DRAWING
radiusFromMass :: Float -> Float
radiusFromMass m 
  | m >= mSun = 45.0
  | m >= 300.0 = 18.0 -- Jupiter
  | m >= 90.0 = 15.0  -- Saturn
  | m >= 1.0 = 6.0    -- Zemlja
  | otherwise = 2.0 + (log (m + 1) * 1.2)

drawTrail :: Body -> Picture
drawTrail Body{..}
  | null trail = Blank
  | otherwise = Graphics.Gloss.color (withAlpha 0.3 color) (line trail)

drawBody :: Body -> Picture
drawBody body@Body{..} = Pictures [drawTrail body, glow, rings, bodyCircle, nameTag]
  where
    (x, y) = position
    radius = radiusFromMass mass
    bodyCircle = translate x y (Graphics.Gloss.color color (circleSolid radius))
    nameTag = translate x (y + radius + 10) $ scale 0.07 0.07 $ Graphics.Gloss.color (withAlpha 0.7 white) (text name)
    rings = if hasRings 
            then translate x y $ Graphics.Gloss.color (withAlpha 0.4 color) $ scale 1.0 0.4 $ circle (radius * 2.0)
            else Blank
    glow = if isSun 
           then translate x y $ Pictures 
                [ Graphics.Gloss.color (withAlpha 0.2 color) (circleSolid (radius * 1.6))
                , Graphics.Gloss.color (withAlpha 0.1 color) (circleSolid (radius * 2.2))
                ]
           else Blank

drawStats :: World -> Picture
drawStats World{..} = 
  let (w, h) = (fromIntegral (fst screenSize), fromIntegral (snd screenSize))
      left = -w/2 + 20; top = h/2 - 30
  in translate left top $ scale 0.08 0.08 $ Pictures
  [ Graphics.Gloss.color cyan (text $ formatDate totalDays),
    translate 0 (-150) (Graphics.Gloss.color white (text $ "Time Speed: " ++ show (round timeScale) ++ " days/sec")),
    translate 0 (-300) (Graphics.Gloss.color yellow (text $ "Charging Mass: " ++ show (round (min 1000 (10 + mouseDownTime * 200))))),
    translate 0 (-450) (Graphics.Gloss.color white (text "PRESETS: [1] Solar System | [2] Earth-Moon | [0] Reset")),
    translate 0 (-600) (Graphics.Gloss.color green (text "CONTROLS: Wheel: Zoom | Hold +/- : Zoom | Hold [ / ] : Time | R-Click: Explosion"))
  ]

drawWorld :: World -> Picture
drawWorld world@World{..} = Pictures
  [ scale cameraZoom cameraZoom $
    translate (negate (fst cameraOffset)) (negate (snd cameraOffset)) $
    Pictures (map drawBody bodies ++ [drawLaunchLine world, drawExplosionEffect world]),
    drawStats world
  ]

drawExplosionEffect :: World -> Picture
drawExplosionEffect World{..} = case explosionPos of
  Just ((ex, ey), t) -> translate ex ey $ Graphics.Gloss.color (withAlpha (t/0.5) orange) (circle ( (0.5 - t) * 1000 ))
  Nothing -> Blank

drawLaunchLine :: World -> Picture
drawLaunchLine World{..} = case (mouseDown, mouseCurrent, draggedBody) of
  (Just start, Just current, Nothing) -> 
    Pictures [ Graphics.Gloss.color white (line [start, current])
             , translate (fst current) (snd current) (Graphics.Gloss.color white (circle 5))
             ]
  (Just start, Just current, Just _) -> 
    Graphics.Gloss.color cyan (line [start, current])
  _ -> Blank

-- PRESETS
createOrbitingBody :: Point -> Vector -> Float -> Float -> Float -> Color -> Bool -> String -> Body
createOrbitingBody (sx, sy) (vx, vy) mCentral dist mBody col rings name =
  let vMag = sqrt (gConst * mCentral / dist)
  in Body (sx + dist, sy) (vx, vy + vMag) mBody col [] False rings name 0

getSolarSystem :: [Body]
getSolarSystem = 
  let sun = Body (0, 0) (0.1, 0.05) mSun yellow [] True False "SUN" 0
      (sx, sy) = position sun; (vx, vy) = velocity sun
      rE = 300.0
      earth = createOrbitingBody (sx, sy) (vx, vy) mSun rE 1.0 blue False "Earth"
      (ex, ey) = position earth; (evx, evy) = velocity earth
      moon = createOrbitingBody (ex, ey) (evx, evy) 1.0 35 0.0123 (greyN 0.7) False "Moon"
  in [ sun
     , createOrbitingBody (sx, sy) (vx, vy) mSun (rE * 0.387) 0.055 (greyN 0.6) False "Mercury"
     , createOrbitingBody (sx, sy) (vx, vy) mSun (rE * 0.723) 0.815 orange False "Venus"
     , earth, moon
     , createOrbitingBody (sx, sy) (vx, vy) mSun (rE * 1.524) 0.107 red False "Mars"
     , createOrbitingBody (sx, sy) (vx, vy) mSun (rE * 5.203) 317.8 (makeColorI 210 180 140 255) True "Jupiter"
     , createOrbitingBody (sx, sy) (vx, vy) mSun (rE * 9.537) 95.2 (makeColorI 230 230 150 255) True "Saturn"
     , createOrbitingBody (sx, sy) (vx, vy) mSun (rE * 19.191) 14.5 cyan False "Uranus"
     , createOrbitingBody (sx, sy) (vx, vy) mSun (rE * 30.069) 17.1 azure False "Neptune"
     ]

-- EVENT HANDLING
handleEvent :: Event -> World -> World
handleEvent (EventKey (MouseButton WheelUp) Down _ _) world = world { cameraZoom = cameraZoom world * 1.1 }
handleEvent (EventKey (MouseButton WheelDown) Down _ _) world = world { cameraZoom = cameraZoom world * 0.9 }

handleEvent (EventKey (MouseButton RightButton) Down _ pos) world@World{..} =
  let wPos = screenToWorld pos world
      applyExplosion b = 
        let dist = distance (position b) wPos
            dir = normalize (distanceVector wPos (position b))
            force = mulV (explosionForce / (dist + 100)) dir
        in b { velocity = addV (velocity b) force }
  in world { bodies = map applyExplosion bodies, explosionPos = Just (wPos, 0.5) }

handleEvent (EventKey (MouseButton LeftButton) Down _ pos) world@World{..} =
  let wPos = screenToWorld pos world
      clickedIdx = findIndex (\b -> distance (position b) wPos < radiusFromMass (mass b)) bodies
  in case clickedIdx of
    Just idx -> world { draggedBody = Just idx, mouseDown = Just wPos, mouseCurrent = Just wPos, mouseDownTime = 0.0 }
    Nothing  -> world { mouseDown = Just wPos, mouseCurrent = Just wPos, mouseDownTime = 0.0 }

handleEvent (EventKey (MouseButton LeftButton) Up _ pos) world@World{..} =
  case (draggedBody, mouseDown, mouseCurrent) of
    (Just idx, Just start, Just curr) -> 
      let throwVel = mulV 8.0 (distanceVector start curr)
          newBodies = [if i == idx then b { velocity = throwVel } else b | (i, b) <- zip [0..] bodies]
      in world { bodies = newBodies, draggedBody = Nothing, mouseDown = Nothing, mouseDownTime = 0.0 }
    (Nothing, Just startPos, _) ->
      let wPos = screenToWorld pos world
          newVel = mulV 0.5 (distanceVector wPos startPos)
          newMass = min 1000.0 (10.0 + mouseDownTime * 200.0)
          newCol = palette !! (colorIndex `mod` length palette)
          newName = nasaNames !! (colorIndex `mod` length nasaNames)
          newBody = Body startPos newVel newMass newCol [] False False newName 0
      in world { bodies = newBody : bodies, mouseDown = Nothing, mouseCurrent = Nothing, colorIndex = colorIndex + 1, mouseDownTime = 0.0 }
    _ -> world { draggedBody = Nothing, mouseDown = Nothing, mouseDownTime = 0.0 }

handleEvent (EventMotion pos) world@World{..} =
  let wPos = screenToWorld pos world
  in case draggedBody of
    Just idx -> 
      let newBodies = [if i == idx then b { position = wPos, velocity = (0,0) } else b | (i, b) <- zip [0..] bodies]
      in world { bodies = newBodies, mouseCurrent = Just wPos }
    Nothing -> world { mouseCurrent = Just wPos }

handleEvent (EventKey (Char '1') Down _ _) world = world { bodies = getSolarSystem, cameraZoom = 0.3, totalDays = 0 }
handleEvent (EventKey (Char '2') Down _ _) world = world { bodies = [Body (0,0) (0.1,0) 1.0 blue [] True False "EARTH" 0, createOrbitingBody (0,0) (0.1,0) 1.0 150 0.0123 (greyN 0.7) False "Moon"], cameraZoom = 1.2, totalDays = 0 }
handleEvent (EventKey (Char '0') Down _ _) world = world { bodies = [Body (0,0) (0,0) mSun yellow [] True False "SUN" 0], cameraZoom = 1.0 }
handleEvent (EventKey (Char c) Down _ _) world = world { keysPressed = nub (c : keysPressed world) }
handleEvent (EventKey (Char c) Up _ _) world = world { keysPressed = delete c (keysPressed world) }
handleEvent (EventResize size) world = world { screenSize = size }
handleEvent _ world = world

-- HELPERS
distance :: Point -> Point -> Float
distance (x1, y1) (x2, y2) = sqrt ((x2-x1)**2 + (y2-y1)**2)

screenToWorld :: Point -> World -> Point
screenToWorld (sx, sy) World{..} = (sx / cameraZoom + fst cameraOffset, sy / cameraZoom + snd cameraOffset)

updateWorld :: Float -> World -> World
updateWorld dt world@World{..} = 
  let newTimeScale = if ']' `elem` keysPressed then min 365 (timeScale + 2)
                     else if '[' `elem` keysPressed then max 1 (timeScale - 2)
                     else timeScale
      
      newZoom = if '+' `elem` keysPressed || '=' `elem` keysPressed then cameraZoom * 1.02
                else if '-' `elem` keysPressed then cameraZoom * 0.98
                else cameraZoom
      
      dtScaled = dt * newTimeScale
      numSteps = 25
      subDt = dtScaled / fromIntegral numSteps
      
      finalBodies = iterate (physicsStep subDt) bodies !! numSteps
      bodiesWithTrails = map (\b -> b { trail = take maxTrailLength (position b : trail b) }) finalBodies
      
      sunBody = find isSun bodiesWithTrails
      newOffset = case sunBody of { Just s -> position s; Nothing -> if null bodiesWithTrails then (0,0) else position (head bodiesWithTrails) }
      
      updatedBodies = filter (\b -> isSun b || distance (position (fromJust sunBody)) (position b) > 10) bodiesWithTrails
      
      newExplosion = case explosionPos of
        Just (p, t) -> if t - dt > 0 then Just (p, t - dt) else Nothing
        Nothing -> Nothing
  in world
    { bodies = updatedBodies,
      timeScale = newTimeScale,
      cameraZoom = newZoom,
      cameraOffset = newOffset,
      totalDays = totalDays + dtScaled,
      mouseDownTime = if isJust mouseDown then mouseDownTime + dt else 0.0,
      explosionPos = newExplosion
    }

main :: IO ()
main = play (InWindow "N-Body Ultimate V5" windowSize (10, 10)) black 60 initialWorld drawWorld handleEvent updateWorld

initialWorld :: World
initialWorld = World
  { bodies = getSolarSystem,
    mouseDown = Nothing, mouseCurrent = Nothing, draggedBody = Nothing,
    cameraZoom = 0.3, cameraOffset = (0, 0), colorIndex = 0,
    screenSize = windowSize, timeScale = 1.0, totalDays = 0.0, keysPressed = [], mouseDownTime = 0.0,
    explosionPos = Nothing
  }
