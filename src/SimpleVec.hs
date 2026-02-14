{-# OPTIONS -Wall #-}

module SimpleVec(Vec, vec, magnitude, negateV, sumV, zeroV, (<.>), (^+^), (^-^), (*^), (^*), (^/), xComp, yComp, zComp, iHat, jHat, kHat) where

import Common

data Vec = Vec {
    xComp :: R
,   yComp :: R
,   zComp :: R
} deriving (Eq)

showDouble :: R -> String
showDouble x
    | x < 0 = "(" ++ show x ++ ")"
    | otherwise = show x

instance Show Vec where
    show (Vec x y z) = "vec" ++ showDouble x ++ " "
                             ++ showDouble y ++ " "
                             ++ showDouble z

vec :: R -> R -> R -> Vec
vec = Vec

iHat :: Vec
iHat = vec 1 0 0

jHat :: Vec
jHat = vec 0 1 0

kHat :: Vec
kHat = vec 0 0 1

zeroV :: Vec
zeroV = vec 0 0 0

infixl 6 ^+^ -- vector addition
infixl 6 ^-^ -- vector subtraction
infixr 7 *^  -- scalar multiplication
infixl 7 ^*  -- scalar multiplication
infixr 7 ^/  -- scalar division
infixr 7 <.> -- dot product
infixl 7 ><  -- cross product

type VecDerivative = (R -> Vec) -> R -> Vec

negateV :: Vec -> Vec
negateV (Vec ax ay az) = Vec (-ax) (-ay) (-az)

(^+^) :: Vec -> Vec -> Vec
Vec ax ay az ^+^ Vec bx by bz = Vec (ax+bx) (ay+by) (az+bz)

(^-^) :: Vec -> Vec -> Vec
Vec ax ay az ^-^ Vec bx by bz = Vec (ax-bx) (ay-by) (az-bz)

sumV :: [Vec] -> Vec
sumV = foldr (^+^) zeroV

(*^) :: R -> Vec -> Vec
c *^ Vec ax ay az = Vec (c*ax) (c*ay) (c*az)

(^*) :: Vec -> R -> Vec
Vec ax ay az ^* c = Vec (c*ax) (c*ay) (c*az)

(<.>) :: Vec -> Vec -> R
Vec ax ay az <.> Vec bx by bz = ax*bx+ay*by+az*bz

(><) :: Vec -> Vec -> Vec
Vec ax ay az >< Vec bx by bz = Vec (ay*bz-az*by) (az*bx -ax*bz) (ax*by - ay*bx)

(^/) :: Vec -> R -> Vec
Vec ax ay az ^/ c = Vec (ax/c) (ay/c) (az/c)

magnitude :: Vec -> R
magnitude v = sqrt(v <.> v)

-- >>> let v0 = 20 *^ ihat
-- >>> let v1 = 20 *^ ihat ^-^ 9.8 *^ khat
-- >>> 