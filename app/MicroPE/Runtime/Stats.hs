-- | An obejct to record statistics about PE execution
-- NOTE: for now, it only counts rewrites and dispatches, but can (will) be
-- extended to handle more.
module MicroPE.Runtime.Stats
    ( Stats(..)
    , emptyStats
    , recordDispatch
    , recordRewrite
    , diffStats
    ) where

import qualified Data.Map.Strict as M

-- | A statistics object
data Stats = Stats
    { dispatches :: Int                -- ^ Number of nodes inspected by the reducer, including applications,
                                       -- indirections, primitive heads, and values.
    , rewrites   :: (M.Map String Int) -- ^ How many combinator rewrites were applied, for each primitive
    } deriving (Eq, Show)

-- | An empty Stats object, with the default values set to zero
emptyStats :: Stats
emptyStats = Stats { dispatches = 0, rewrites = M.empty }

-- | Record a dispatch, incrementing the associated counter
recordDispatch :: Stats -> Stats
recordDispatch s = s { dispatches = dispatches s + 1 }

-- | Record that the named primitive drove a rewrite rule to be applied
recordRewrite :: String -> Stats -> Stats
recordRewrite name s =
    s { rewrites = M.insertWith (+) name 1 (rewrites s) }

-- | Difference between a later and an earlier snapshot
diffStats :: Stats -> Stats -> Stats
diffStats later earlier = Stats
    { dispatches = dispatches later - dispatches earlier
    , rewrites = M.filter (/= 0) $
        M.unionWith (+) (rewrites later) (M.map negate (rewrites earlier))
    }
