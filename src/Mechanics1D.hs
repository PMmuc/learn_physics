{-# OPTIONS_GHC -Wall #-}
{-# LANGUAGE FlexibleInstances, MultiParamTypeClasses #-}

module Mechanics1D
(ParticleState, OneBodyForce, DParticleState)
where

import Common
import SimpleVec
import Graphics.Gnuplot.Simple
import Newton2
import Graphics.Gnuplot.Frame.Option (xLabel)

type State1D = (Time, Position, Velocity)
type NumericalMethod s ds = DifferentialEquation s ds -> UpdateFunction s

newtonSecond1D :: Mass
    -> [State1D -> Force]
    -> DifferentialEquation State1D (R, R, R)
newtonSecond1D m fs (t, x0, v0)
    = let fNet = sum [f (t, x0, v0) | f <- fs]
          acc = fNet / m
      in (1, v0, acc)

euler1D :: R        -- time step dt
    -> NumericalMethod State1D (R, R, R)
euler1D dt deriv (t0, x0, v0)
    = let (_, _, dvdt) = deriv (t0, x0, v0)
          t1 = t0 + dt
          x1 = x0 + v0 * dt
          v1 = v0 + dvdt * dt
       in (t1, x1, v1)

euler :: Diff s ds => R -> (s -> ds) -> s -> s
euler dt deriv st0 = shift dt (deriv st0) st0

eulerCromer1D :: R
    -> NumericalMethod State1D (R, R, R)
eulerCromer1D dt deriv (t0, x0, v0)
    = let (_, _, dvdt) = deriv (t0, x0, v0)
          t1 = t0 + dt
          x1 = x0 + v1 * dt
          v1 = v0 + dvdt*dt
    in (t1, x1, v1)

updateTXVEC :: R
    -> Mass
    -> [State1D -> Force]
    -> State1D -> State1D
updateTXVEC dt m fs = eulerCromer1D dt (newtonSecond1D m fs)

class RealVectorSpace ds where
    (+++) :: ds -> ds -> ds
    scale :: R -> ds -> ds

instance RealVectorSpace (R, R, R) where
    (dtdt0, dxdt0, dvdt0) +++ (dtdt1, dxdt1, dvdt1)
        = (dtdt0 + dtdt1, dxdt0 + dxdt1, dvdt0 + dvdt1)
    scale w (dtdt0, dxdt0, dvdt0) = (w*dtdt0, w*dxdt0, w*dvdt0)

class RealVectorSpace ds => Diff s ds where
    shift :: R -> ds -> s -> s

instance Diff State1D (R, R, R) where
    shift dt (dtdt, dxdt, dvdt) (t,x,v)
        = (t + dtdt * dt, x + dxdt*dt, v+ dvdt*dt)

instance Diff MState (R, R, R) where
    shift dt (dtdt, dxdt, dvdt) (t,m,x,v)
        = (t + dtdt * dt, m, x + dxdt*dt, v + dvdt*dt)

solver :: NumericalMethod s ds -> DifferentialEquation s ds -> s -> [s]
solver method = iterate . method
      
updateTXV :: R -- dt
    -> Mass
    -> [State1D -> Force]
    -> UpdateFunction State1D -- state update function
updateTXV dt m fs = euler1D dt (newtonSecond1D m fs)

statesTXV :: R
    -> Mass
    -> State1D -- initial state
    -> [State1D -> Force]
    -> [State1D]
statesTXV dt m txv0 fs = iterate (updateTXV dt m fs) txv0

statesTXVEC :: R
    -> Mass
    -> State1D -- initial state
    -> [State1D -> Force]
    -> [State1D]
statesTXVEC dt m txv0 fs = iterate (updateTXVEC dt m fs) txv0

velocity1D :: [State1D]
    -> Time -> Velocity
velocity1D sts t
    = let (t0, _, _) = head sts
          (t1, _, _) = sts !! 1
          dt = t1 - t0
          numSteps = abs $ round (t / dt)
          (_, _, v0) = sts !! numSteps
       in v0

position1D :: [State1D]
    -> Time -> Position
position1D sts t
    = let (t0, _, _) = head sts
          (t1, _, _) = sts !! 1
          dt = t1 - t0
          numSteps = abs $ round (t / dt)
          (_, x0, _) = sts !! numSteps
      in x0

velocityFtxv :: R -- time step
    -> Mass
    -> State1D -- initial state
    -> [State1D -> Force] -- list of force funcs
    -> Time -> Velocity
velocityFtxv dt m txv0 fs
    = velocity1D (statesTXV dt m txv0 fs)

positionFtxv :: R
    -> Mass
    -> State1D
    -> [State1D -> Force]
    -> Time -> Position
positionFtxv dt m txv0 fs
    = position1D (statesTXV dt m txv0 fs)

velocityFtxvec :: R -- time step
    -> Mass
    -> State1D -- initial state
    -> [State1D -> Force] -- list of force funcs
    -> Time -> Velocity
velocityFtxvec dt m txv0 fs
    = velocity1D (statesTXVEC dt m txv0 fs)

positionFtxvec :: R
    -> Mass
    -> State1D
    -> [State1D -> Force]
    -> Time -> Position
positionFtxvec dt m txv0 fs
    = position1D (statesTXVEC dt m txv0 fs)

springForce :: R -> State1D -> Force
springForce k (_, x0, _) = -(k * x0)

dampedHOForces :: [State1D -> Force]
dampedHOForces = [springForce 0.8
    ,\(_, _, v0) -> fAir 2 1.225 (pi *0.02**2) v0
    ,\_ -> -(0.0027 * 9.80665)]

dampedHOStates :: [State1D]
dampedHOStates = statesTXV 0.001 0.0027 (0.0, 0.1, 0.0) dampedHOForces

dampedHOGraph :: IO()
dampedHOGraph
    = plotPath [Title "Ping Pong Ball on a Slinky"
               ,XLabel "Time (s)"
               ,YLabel "Position (m)"
               ,PNG "dho.png"
               ,Key Nothing
               ] [(t,x) | (t,x,_) <- take 3000 dampedHOStates]

outputStates :: [State1D] -> IO()
outputStates  = foldr ((>>) . output1DState) (pure ())

dampedHOStatesOutput :: Int -> IO()
dampedHOStatesOutput num
     = let states = take num dampedHOStates
     in outputStates states 

output1DState :: State1D -> IO()
output1DState (t0, x0, v0) =
    putStrLn $ show t0 ++ " " ++ show x0 ++ " " ++ show v0

pingpongPosition :: Time -> Position
pingpongPosition = positionFtxv 0.001 0.0027 (0, 0.1, 0) dampedHOForces

pingpongVelocity :: Time -> Velocity
pingpongVelocity = velocityFtxv 0.001 0.0027 (0, 0.1, 0) dampedHOForces

dampedHOGraph2 :: IO()
dampedHOGraph2 =
    plotFunc [Title "Ping Pong Ball on a Slinky"
             ,XLabel "Time (s)"
             ,YLabel "Position (m)"
             ,Key Nothing] [0, 0.01..3] pingpongPosition

dampedHOGraph3 :: IO()
dampedHOGraph3 =
    plotFunc [Title "Ping Pong Ball on a Slinky"
             ,XLabel "Time (s)"
             ,YLabel "Velocity (m/s)"
             ,Key Nothing] [0, 0.01..3] pingpongVelocity


rungeKutta4 :: Diff s ds => R -> (s -> ds) -> s -> s
rungeKutta4 dt deriv st0
    = let m0 = deriv st0
          m1 = deriv (shift (dt/2) m0 st0)
          m2 = deriv (shift (dt/2) m1 st0)
          m3 = deriv (shift dt   m2 st0)
      in shift (dt/6) (m0 +++ m1 +++ m1 +++ m2 +++ m2 +++ m3) st0

exponential :: DifferentialEquation (R, R, R) (R, R, R)
exponential (_, x0, v0) = (1, v0, x0)

projectileForces :: [State1D -> Force]
projectileForces = [
        \(_, _, _) -> -(0.056 * 9.80665)
    ]

projectilePosition :: Time -> Position
projectilePosition = positionFtxv 0.001 0.056 (0, 0, 10) projectileForces

projectileMotionGraph :: IO ()
projectileMotionGraph =
    plotFunc [Title "Projectile Motion"
             ,XLabel "Time (s)"
             ,YLabel "Position (m)"
             ,Key Nothing] [0, 0.01..3] projectilePosition
---------------------------------------------
-- Exercise 15.3
---------------------------------------------
update2 :: (R, R, R)
    -> (R, R, R)
update2 (t0, v0, x0) =
    (
        1,
        -(3*x0)+4*cos(2*t0)-2*v0,
        v0
    )

-- >>> take 3 $ solver (euler 0.1) update2 (0, 2, 1)
-- [(0.0,2.0,1.0),(0.1,1.7,1.2),(0.2,1.3920266311364966,1.3699999999999999)]



-- Exercise 15.5

exactSolution :: Time -> Position
exactSolution t =
    0.01*cos(182.57*t)

ex155Force :: [State1D -> Force]
ex155Force = [
        springForce 100000
    ]

ex155Solver :: R -> Time -> Position
ex155Solver dt = positionFtxv dt 3 (0, 0.01, 0) ex155Force

ex155SolverCromer :: R -> Time -> Position
ex155SolverCromer dt =
    positionFtxvec dt 3 (0, 0.01, 0) ex155Force

ex155Graph :: IO()
ex155Graph =
    plotListsStyle [Title "Exercise 15.5: Good, Bad Euler"
             ,XLabel "Time (s)"
             ,YLabel "Position (m)"
             ,Key $ Just ["bottom right"]] 
             [ 
             (defaultStyle {lineSpec = CustomStyle [LineTitle "Bad Euler"]}, [(x, ex155Solver 0.001 x) | x <- [0,0.001..0.1 :: Double]])
             , (defaultStyle {lineSpec = CustomStyle [LineTitle "Good Euler"]}, [(x, ex155Solver 0.00001 x) | x <- [0,0.001..0.1 :: Double]])
             ,(defaultStyle {lineSpec = CustomStyle [LineTitle "Exact Solution"]}, [(x, exactSolution x) | x <- [0,0.001..0.1 :: Double]])
             ,(defaultStyle {lineSpec = CustomStyle [LineTitle "Euler Cromer dt=0.001"]}, [(x, ex155SolverCromer 0.001 x) | x <- [0,0.001..0.1 :: Double]])
             ]

-- Exercise 15.6
-- Bowling ball mass = 5kg
-- Bowling ball diameter = 20cm
ex156BowlingForces :: [State1D -> Force]
ex156BowlingForces = [
        \_ -> -(9.8066*5)
        ,\(_,_,v0) -> fAir 0.5 1.225 (pi*0.2**2) v0
    ]

-- Ping Pong ball mass = 2,7g
-- diameter = 2cm
ex156PingPongForces :: [State1D -> Force]
ex156PingPongForces = 
    [\_-> -(9.80665*0.0027)
    --,\(_,_,v0) -> fAir 0.5 1.225 (pi*0.02**2) v0
    ]

velocityBowling :: R -> Time -> Velocity
velocityBowling height =
    velocityFtxv 0.01 5 (0, height, 0) ex156BowlingForces

velocityPingPong :: R -> Time -> Velocity
velocityPingPong height =
    velocityFtxv 0.01 0.0027 (0, height, 0) ex156PingPongForces

positionBowling :: R -> Time -> Position
positionBowling height t =
    let x = positionFtxv 0.01 5 (0, height, 0) ex156BowlingForces t
    in max x 0

positionPingPong :: R -> Time -> Position
positionPingPong height t =
    let x = positionFtxv 0.01 0.0027 (0, height, 0) ex156PingPongForces t
    in max x 0

ex156PosGraph :: IO ()
ex156PosGraph =
    plotListsStyle [Title "Exercise 15.6: Ping-Pong and Bowling Ball Position"
             ,XLabel "Position (m)"
             ,YLabel "Velocity (m/s)"
             ,Key $ Just ["bottom right"]] 
             [(defaultStyle {lineSpec = CustomStyle [LineTitle "Bowling 100m"]}, [(positionBowling 100 x, velocityBowling 100 x) | x <- [0,0.1..20 :: Double]])
             ,(defaultStyle {lineSpec = CustomStyle [LineTitle "Bowling 500m"]}, [(positionBowling 500 x, velocityBowling 500 x) | x <- [0,0.1..50 :: Double]])
             ,(defaultStyle {lineSpec = CustomStyle [LineTitle "Ping Pong 100m"]}, [(positionPingPong 100 x, velocityPingPong 100 x) | x <- [0,0.1..20 :: Double]])
             ,(defaultStyle {lineSpec = CustomStyle [LineTitle "Ping Pong 500m"]}, [(positionPingPong 500 x, velocityPingPong 500 x) | x <- [0,0.1..80 :: Double]])
             ]
    
    
ex156Graph :: IO()
ex156Graph =
    plotListsStyle [Title "Exercise 15.6: Ping-Pong and Bowling Ball Velocity"
             ,XLabel "Time (s)"
             ,YLabel "Velocity (m/s)"
             ,Key $ Just ["bottom right"]] 
             [(defaultStyle {lineSpec = CustomStyle [LineTitle "Bad Euler"]}, [(x, velocityBowling 100 x) | x <- [0,0.1..5 :: Double]])
             ,(defaultStyle {lineSpec = CustomStyle [LineTitle "Bad Euler"]}, [(x, velocityBowling 500 x) | x <- [0,0.1..5 :: Double]])
             ,(defaultStyle {lineSpec = CustomStyle [LineTitle "Ping Pong"]}, [(x, velocityPingPong 500 x) | x <- [0,0.1..5 :: Double]])
             ]

-- Exercise 158
-- mass m = 3, k = 12 N/m
-- mu_k=0.3

ex158Forces :: [State1D -> Force]
ex158Forces = [
        springForce 12,
        \(_, _, v0) -> if signum v0 == 1 then -(0.3*3*9.80665) else 0.3*3*9.80665
    ]

ex158Position :: Time -> Position
ex158Position = positionFtxv 0.001 3 (0, 0.1, 0) ex158Forces

ex158Graph :: IO ()
ex158Graph =
    plotFunc [Title "Exercise 15.9: "
             ,XLabel "Time (s)"
             ,YLabel "Position (m)"
             ,Key Nothing]
             [0, 0.01..3] ex158Position


-- Exercise 15.9
earthGravity :: Mass -> State1D -> Force
earthGravity m _ = let g = 9.80665
                    in -m * g

type MState = (Time, Mass, Position, Velocity)

earthGravity2 :: MState -> Force
earthGravity2 (_, m, _, _) = let g = 9.80665
                                in -m*g


-- (time, mass, position, velocity) -> R
-- (time, position, velocity)
newtonSecond1DM :: [MState -> Force] -> MState -> (R, R, R)
newtonSecond1DM fs (t0, m0, x0, v0) =
    let total_force = sum [f (t0, m0, x0, v0) | f <- fs]
        acc = total_force / m0
    in (t0, v0, acc)

euler1DM :: Diff s ds => R -> (s -> ds) -> s -> s
euler1DM dt deriv st0
    = shift dt (deriv st0) st0

statesTXV2 :: R
    -> MState
    -> [MState -> Force]
    -> [MState]
statesTXV2 dt st0 fs
    = solver (euler1DM dt) (newtonSecond1DM fs) st0

position1DM :: [MState] -> Time -> Position
position1DM sts t =
    let (t0, _, _, _) = head sts
        (t1, _, _, _) = sts !! 1
        dt = t1 - t0
        numSteps = abs $ round (t / dt)
        (_, _, x0, _) = sts !! numSteps
    in x0

positionFtvx2 :: R
    -> MState
    -> [MState -> Force]
    -> Time -> Position
positionFtvx2 dt (t0, m0, x0, v0) fs
    = position1DM (statesTXV2 dt (t0, m0, x0, v0) fs) 


updateTXV2 :: R
    -> [MState -> Force]
    -> MState
    -> MState
updateTXV2 dt fs
    = euler1DM dt (newtonSecond1DM fs)

-- Exercise 15.10
-- inter atomic distance
keff :: R -- dissociation energy D_e
    -> R -- equilibrium r_e
    -> R -- spring constant
keff de re = (72*de)/re**2

omega :: R -- keff
    -> R -- mass
    -> R -- omega
omega keff m = sqrt $ keff / m

period :: R -- omega
    -> R -- period
period omega = (2*pi)/omega
