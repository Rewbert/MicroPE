-- | Bounded trace of nodes visited by the reducer.
module MicroPE.Runtime.Trace where

import qualified Data.Sequence as Seq
import Data.Sequence (Seq, (|>))

import MicroPE.Heap.Ptr (Ptr)
import MicroPE.Node (Node)

-- | One reducer visit. Recorded pointers do not keep their cells alive.
data TraceEntry = TraceEntry
    { tracePtr       :: Ptr   -- ^ Pointer to the visited cell
    , traceNode      :: Node  -- ^ Node at the time of the visit
    , traceSpineArgs :: [Ptr] -- ^ Spine arguments in application order, nearest the head first
    }

-- | Trace configuration and entries, ordered from oldest to newest.
data Trace = Trace
    { traceEnabled :: Bool           -- ^ Whether visits are recorded
    , traceLimit   :: Int            -- ^ Maximum number of entries
    , traceEntries :: Seq TraceEntry -- ^ Most recent visits
    }

-- | An initially disabled trace with no entries.
emptyTrace :: Trace
emptyTrace = Trace False 0 Seq.empty

-- | Enable tracing with a fresh buffer of the given positive capacity.
startTrace :: Int -> Trace
startTrace n = Trace True n Seq.empty

-- | Record a visit, discarding the oldest entry if the buffer is full.
recordTrace :: TraceEntry -> Trace -> Trace
recordTrace entry t
    | not (traceEnabled t) = t
    | Seq.length entries < traceLimit t = t { traceEntries = entries |> entry }
    | otherwise = t { traceEntries = Seq.drop 1 entries |> entry }
  where
    entries :: Seq TraceEntry
    entries = traceEntries t
