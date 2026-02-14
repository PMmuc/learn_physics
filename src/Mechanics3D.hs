
module Mechanics3D()
where

import Common(R)
import SimpleVec(Vec, zeroV, sumV, (^/), (<.>), (^-^), (*^), (^+^), (^*), iHat, kHat, magnitude)
import Data.IORef (atomicWriteIORef)

data ParticleState = ParticleState {
    mass :: R
,   charge :: R
,   time :: R
,   posVec :: Vec
,   velocity :: Vec
} deriving(Show)

defaultParticleState :: ParticleState
defaultParticleState = ParticleState {
    mass = 1
,   charge = 0
,   time = 0
,   posVec = zeroV
,   velocity = zeroV
}


rockState :: ParticleState
rockState
    = defaultParticleState { mass = 2
                           , velocity = 3 *^ iHat ^+^ 4 *^ kHat}


type OneBodyForce = ParticleState -> Vec

data DParticleState = DParticleState { 
    dmdt :: R   -- rate at which mass changes
,   dqdt :: R   -- rate at which charge changes
,   dtdt :: R   -- rate at which time changes
,   drdt :: Vec -- rate at which position changes
,   dvdt :: Vec -- rate at which velocity changes
}

newtonSecondPS :: [OneBodyForce]
    -> ParticleState -> DParticleState
newtonSecondPS fs st
    = let fNet = sumV [f st | f <- fs]
          v = velocity st
          acc = fNet ^/ mass st
        in 
            DParticleState 
            {dmdt = 0
            ,dqdt = 0
            ,dtdt = 1
            ,drdt = v
            ,dvdt = acc
            }

earthSurfaceGravity :: OneBodyForce
earthSurfaceGravity st
    = let g = 9.80665
       in (-mass st * g) *^ kHat

sunGravity :: OneBodyForce
sunGravity (ParticleState m _q _t r _v)
    = let bigG = 6.67408e-11
          sunMass = 1.98848e30
       in (-bigG * sunMass * m) *^ r ^/ magnitude r**3

airResistance :: R -- drag coefficient
    -> R            -- air density
    -> R            -- cross-sectional area of object
    -> OneBodyForce
airResistance drag rho area (ParticleState _m _q _t _r v) =
    (-0.5*drag*rho*area*magnitude v) *^ v

windForce :: Vec -- wind velocity
    -> R         -- drag coefficient
    -> R         -- density
    -> R         -- cross sectional area
    -> OneBodyForce
windForce vWind drag rho area (ParticleState _m _q _t _r v)
    = let vRel = v ^-^ vWind
        in (-0.5*drag*rho*area*magnitude vRel) *^ vRel



relativityPS :: [OneBodyForce] -> ParticleState -> DParticleState
relativityPS fs st
    = let fNet = sumV [f st | f <- fs]
          c = 299794258 -- m/s
          m = mass st
          v = velocity st
          u = v ^/ c
          acc = sqrt ( 1 - u <.> u) *^ (fNet ^-^ (fNet <.> u) *^ u) ^/ m
      in DParticleState {
        dmdt = 0        -- dm/dt
      , dqdt = 0        -- dq/dt
      , dtdt = 1        -- dt/dt
      , drdt = v        -- dr/dt
      , dvdt = acc      -- dv/vt
    }

