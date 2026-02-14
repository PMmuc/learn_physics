{-# OPTIONS -Wall #-}
{-# LANGUAGE MultiParamTypeClasses #-}
module MultipleObjects() where

import SimpleVec
import Mechanics1D

type TwoBodyForce
    = ParticleState
    -> ParticleState
    -> ForceVector

type ForceVector = Vec