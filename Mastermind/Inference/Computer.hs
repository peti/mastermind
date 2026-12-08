module Mastermind.Inference.Computer (configSpace, validConfigs) where

import Combinatorics (variate)
import Mastermind.Types

configSpace :: [Config]
configSpace = toConfig <$> variate arity alphabet

validConfigs :: History -> [Config]
validConfigs hst = [ cfg | cfg <- configSpace, isValid cfg ]
  where
    isValid :: Config -> Bool
    isValid cfg = and [ match cfg guess == m | (guess, m) <- hst ]
