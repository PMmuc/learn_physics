module Integration(integral, integralN, antiDerivative, velFromAcc, posFromVel, yRock, yRock30, vRock)
where

import Common
import Control.Applicative (Alternative(some))

type Integration =  (R -> R) -- function
    -> R -- lower limit
    -> R -- upper limit
    -> R -- result

integral :: R -> Integration
integral dt f a b
    = sum [f t * dt | t <- [a+dt/2, a+3*dt/2 .. b - dt/2]]

integralN :: Int -> Integration
integralN n f a b
    = let dt = (b - a) / fromIntegral n
        in integral dt f a b


-- >>> integral 0.01 (\x -> x**2) 0 1
-- 0.33332499999999987

type AntiDerivative = R -- initial value
        -> (R -> R) -- function
        -> (R -> R) -- antiderivative of function
        
antiDerivative :: R -> AntiDerivative
antiDerivative dt v0 a t = v0 + integral dt a 0 t


velFromAcc :: R -- dt
        -> Velocity -- initial velocity
        -> (Time -> Acceleration) -- acceleration function
        -> (Time -> Velocity) -- velocity function
velFromAcc = antiDerivative

posFromVel :: R
        -> Position
        -> (Time -> Velocity)
        -> (Time -> Position)
posFromVel = antiDerivative

yRock30 ::  R -> R
yRock30 t = 30 * t - 0.5 * 9.8 * t**2

yRock :: R -> R -> R
yRock v0 t = v0 * t - 0.5 * 9.8 * t**2

vRock :: R -> R -> R
vRock v0 t = v0 - 9.8 * t

greaterThanOrEq7' :: Int -> Bool
greaterThanOrEq7' n 
    | n <= 7 = True
    | otherwise = False

moreThanSixEl :: [a] -> Bool
moreThanSixEl xs = length xs > 6

-- >>> moreThanSixEl [1,2,3,4,5,6,7]
-- True

-- >>> [yRock30 t | t <- [0, 0.1..6]]
-- [0.0,2.951,5.804,8.559000000000001,11.216,13.775,16.236000000000004,18.599000000000004,20.863999999999997,23.031,25.1,27.070999999999998,28.944000000000003,30.719,32.396,33.975,35.455999999999996,36.839000000000006,38.123999999999995,39.31100000000001,40.4,41.391,42.28399999999999,43.07900000000001,43.776,44.375,44.876,45.278999999999996,45.584,45.791000000000004,45.9,45.91099999999999,45.823999999999984,45.638999999999996,45.356,44.974999999999994,44.49599999999999,43.91899999999998,43.244,42.47099999999999,41.599999999999994,40.630999999999986,39.56399999999999,38.399,37.13599999999998,35.77499999999999,34.316,32.75899999999997,31.103999999999985,29.35099999999997,27.499999999999986,25.550999999999988,23.50399999999999,21.35899999999998,19.115999999999985,16.774999999999977,14.335999999999984,11.798999999999978,9.163999999999987,6.430999999999983,3.5999999999999943]

-- >>> :type take
-- take :: Int -> [a] -> [a]

-- >>> :type map not
-- map not :: [Bool] -> [Bool]

-- >>> greaterThanOrEq7' 8
-- False
