module Newton2(fAir, UpdateFunction, DifferentialEquation)
where

import Graphics.Gnuplot.Simple
import Common
import Integration


type UpdateFunction s = s -> s
type DifferentialEquation s ds = s -> ds

-- constant net force
velocityCF :: Mass
    -> Velocity
    -> [Force]
    -> Time -> Velocity
velocityCF m v0 fs
    = let fNet = sum fs
          a0   = fNet / m
          v t  = v0 + a0 * t
      in v

-- constant net force
positionCF :: Mass
    -> Position
    -> Velocity
    -> [Force]
    -> Time -> Position
positionCF m x0 v0 fs
    = let fNet = sum fs
          a0 = fNet / m
          x t = x0 + v0 * t + a0*t**2 * 0.5
      in x


velocityCF' :: Mass
    -> Velocity
    -> [Force]
    -> Time -> Velocity
velocityCF' m v0 fs t
    = let fNet = sum fs
          a0 = fNet / m
          v t0 = v0 + a0 * t0
       in v t

    
carGraph :: IO()
carGraph = plotFunc [Title "Car on an air track"
                    , XLabel "Time (s)"
                    , YLabel "Velocity of Car (m/s)"
                    , PNG "CarVelocity.png"
                    , Key Nothing
                    ] [0..4 :: Time] (velocityCF 0.1 0.6 [0.04, -0.08])

carGraphPos :: IO ()
carGraphPos = plotFunc [Title "Car on an air track"
                    , XLabel "Time (s)"
                    , YLabel "Position of Car (m)"
                    , PNG "CarPosition.png"
                    , Key Nothing
                    ] [0, 0.1..4 :: Time] (positionCF 0.1 (-1.0) 0.6 [0.04, -0.08])


-- Net force depending on time
sumF :: [R -> R] -> R -> R
sumF fs x = sum [f x | f <- fs]

velocityFt :: R -> Mass -> Velocity -> [Time -> Force] -> Time -> Velocity
velocityFt dt m v0 fs
    = let fNet = sumF fs
          a t = fNet t / m
      in antiDerivative dt v0 a

positionFt :: R -> Mass -> Position -> Velocity -> [Time -> Force] -> Time -> Velocity
positionFt dt m x0 v0 fs
    = antiDerivative dt x0 (velocityFt dt m v0 fs)

pedalCost :: Time -> Force
pedalCost t
    = let tCycle = 20
          nComplete :: Int
          nComplete = truncate (t/tCycle)
          remainder = t - fromIntegral nComplete * tCycle
      in if remainder < 10
        then 10
        else 0


childGraph :: IO()
childGraph
    = plotFunc [Title "Child pedaling then coasting"
               ,XLabel "Time (s)"
               ,YLabel "Position of Bike (m)"
               ,PNG "ChildPosition.png"
               ,Key Nothing][0..40 :: R] (positionFt 0.1 20 0 0 [pedalCost])

-- net force depending on velocity
fAir :: R -- drag coefficient
    -> R -- air density
    -> R -- cross sectional area of object
    -> Velocity
    -> Force
fAir drag rho area v = -drag * rho * area * abs v * v / 2


newtonSecondV :: Mass
    -> [Velocity -> Force]
    -> DifferentialEquation Velocity R
newtonSecondV m fs v0 = sum [f v0 | f <- fs] / m

updateVelocity :: R
    -> Mass
    -> [Velocity -> Force]
    -> Velocity
    -> Velocity
updateVelocity dt m fs v0
    = v0 + newtonSecondV m fs v0* dt

velocityFv :: R -- time step
    -> Mass
    -> Velocity
    -> [Velocity -> Force]
    -> Time -> Velocity
velocityFv dt m v0 fs t =
    let numSteps = abs $ round (t/dt)
    in iterate (updateVelocity dt m fs) v0 !! numSteps

positionFv :: R
    -> Mass
    -> Position
    -> Velocity
    -> [Velocity -> Force]
    -> Time -> Position
positionFv dt m x0 v0 fs =
    posFromVel dt x0 (velocityFv dt m v0 fs)

bikeVelocity :: Time -> Velocity
bikeVelocity = velocityFv 0.3 70 0 [const 100, fAir 2 1.225 0.6]

bikeVelocity' :: Time -> Velocity
bikeVelocity' = velocityFtv 1 70 (0, 0) [\(_, _) -> 100
                                        ,\(_, v) -> fAir 2 1.225 0.6 v]

bikeGraph :: IO()
bikeGraph = plotFunc [Title "Bike velocity"
                     ,XLabel "Time (s)"
                     ,YLabel "Velocity of Bike (m/s)"
                     ,PNG "BikeVelocity2.png"
                     ,Key Nothing] [0, 0.3..60] bikeVelocity


-- net force depending on time and velocity
newtonSecondTV :: Mass
    -> [(Time, Velocity) -> Force] -- force funcs
    -> DifferentialEquation (Time, Velocity) (R, R)
newtonSecondTV m fs (t, v0)
    = let fNet = sum [f (t, v0) | f <- fs]
          acc = fNet / m
      in (1, acc)

updateTV :: R
    -> Mass
    -> [(Time, Velocity) -> Force]
    -> UpdateFunction (Time, Velocity)
updateTV dt m fs (t, v0)
    = let (dtdt, dvdt) = newtonSecondTV m fs (t, v0)
        in (t + dtdt*dt,
            v0 + dvdt * dt)

statesTV :: R
    -> Mass
    -> (Time, Velocity)
    -> [(Time, Velocity) -> Force]
    -> [(Time, Velocity)]
statesTV dt m tv0 fs
    = iterate (updateTV dt m fs) tv0

velocityFtv :: R
    -> Mass
    -> (Time, Velocity)
    -> [(Time, Velocity) -> Force]
    -> Time -> Velocity
velocityFtv dt m tv0 fs t
    = let numSteps = abs $ round (t/dt)
        in snd $ statesTV dt m tv0 fs !! numSteps

-- exercise 14.9
positionFtv :: R
    -> Mass
    -> Position
    -> Velocity
    -> [(Time, Velocity) -> Force]
    -> Time -> Velocity
positionFtv dt m x0 v0 fs
    = posFromVel dt x0 (velocityFtv dt m (0, 0) fs)

pedalCoastAir :: [(Time, Velocity)]
pedalCoastAir = statesTV 0.1 20 (0, 0)
                [\(t,_) -> pedalCost t
                ,\(_, v) -> fAir 2 1.225 0.5 v]

pedalCoastAirPos :: Time -> Velocity
pedalCoastAirPos = positionFtv 0.5 20 0 0 
                [\(t,_) -> pedalCost t
                ,\(_, v) -> fAir 2 1.225 0.5 v]

pedalCoastAir' :: Time -> Velocity
pedalCoastAir' = velocityFtv 0.5 20 (0, 0)
                [\(t,_) -> pedalCost t
                ,\(_, v) -> fAir 2 1.225 0.5 v]

pedalCoastAirGraph :: IO()
pedalCoastAirGraph
    = plotPath [Title "Pedaling and coasting with air"
               ,XLabel "Tims (s)"
               ,YLabel "Velocity of Bike (m/s)"
               ,PNG "pedalCoastAirGraph.png"
               ,Key Nothing
               ] (takeWhile (\(t,_) -> t <= 100) pedalCoastAir)

pedalCoastAirGraph' :: IO()
pedalCoastAirGraph'
    = plotFunc [Title "Pedaling and coasting with air"
               ,XLabel "Tims (s)"
               ,YLabel "Velocity of Bike (m/s)"
               ,PNG "pedalCoastAirGraph.png"
               ,Key Nothing
               ] [0,1..100]  pedalCoastAir'

pedalCoastAirPosGraph :: IO ()
pedalCoastAirPosGraph
    = plotFunc [Title "Pedaling and coasting with air"
               ,XLabel "Time (s)"
               ,YLabel "Position of Bike (m)"
               ,PNG "pedalCoastAirPosGraph.png"
               ,Key Nothing] [0,1..100] pedalCoastAirPos



-- >>> velocityFv 0.5 70 0 [const 100, fAir 2 1.225 0.6] 1.5

-- >>> pedalCostAir !! 18

-- >>> bikeVelocity 1.5

-- Exercise 14.12
updateExample :: (Time, Velocity)
    -> (Time, Velocity)
updateExample (t, v) = (t+0.1, v + (4.0*cos(2.0*t)-3.0*v) * 0.1)

-- >>> updateExample (0, 2)
-- (0.1,1.8)
-- >>> updateExample (0.1, 1.8)
-- (0.2,1.6520266311364966)
-- >>> updateExample (0.2, 1.65202663)
-- (0.30000000000000004,1.524843038601154)

-- Exercise 14.13
exactSolution :: R -> R
exactSolution t = 8 * exp(-t)

eulerSolution :: R -> Time -> Velocity
eulerSolution dt
    = velocityFtv dt 1 (0, 8) [\(_, v0) -> -v0]


exGraph :: IO()
exGraph =
    plotListsStyle [Title "Exercise 14.13"
             ,XLabel "Time (s)"
             ,YLabel "Velocity of Object (m)"
             ,PNG "exercise14.13-1.png"
             ,Key $ Just ["bottom right"]] 
             
             [ (defaultStyle {lineSpec = CustomStyle [LineTitle "Exact Solution"]}, [(x, exactSolution x) | x <- [0,0.5..10 :: Double]])
             , (defaultStyle {lineSpec = CustomStyle [LineTitle "Good Euler dt=0.1"]}, [(x, eulerSolution 0.1 x) | x <- [0,0.5..10 :: Double]])
             , (defaultStyle {lineSpec = CustomStyle [LineTitle "Bad Euler dt=0.5"]}, [(x, eulerSolution 0.5 x) | x <- [0,0.5..10 :: Double]])
             ]

