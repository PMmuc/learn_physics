module Plotting() where

import Graphics.Gnuplot.Simple
import Common
import Integration

square :: R -> R
square x = x **2

mySin :: R -> R
mySin = sin

plot1 :: IO()
plot1 = plotFunc [] [-10.0, -9.99..10.0] mySin

plot2 :: IO()
plot2 = plotFunc [] [0, 0.1..6] yRock30

plot3 :: IO()
plot3 = plotFunc [] [0, 0.1..4] (yRock 20)