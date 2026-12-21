-- | Recognise recursive calls during specialisation. For instance, if
-- @g x@ reduces to @observe lists x nil cons@, a later occurrence of
-- @nounroll lists (x + 1) nil cons@ can become a call to the specialised
-- @g@ with argument @x + 1@.
module MicroPE.Fusion (withFusion, observe, foldBack) where

import Control.Monad.State
import qualified Data.IntSet as IS
import Data.List (stripPrefix)

import MicroPE.GC (live)
import qualified MicroPE.Heap as H
import MicroPE.Heap.Ptr
import MicroPE.Node
import MicroPE.Runtime.Machine

-- | Allow one observation while specialising a unary function. Here @root@
-- is the original function and @body@ is its application to the dummy @x@.
-- Nested continuations share the enclosing observation.
withFusion :: Ptr -> Ptr -> [Ptr] -> Eval Ptr -> Eval Ptr
withFusion root body [x] specialise = do
    context <- gets fusion
    case context of
        Nothing -> do
            modify $ \m -> m { fusion = Just (Awaiting body x) }
            result <- specialise
            final <- gets fusion
            modify $ \m -> m { fusion = Nothing }
            case final of
                Just (Recorded self _ _) -> do
                    -- Now that x has been abstracted out, recursive calls
                    -- through self can refer to the specialised function.
                    -- Eta reduction of (\x -> self x) leaves just self.
                    -- Keep the original function instead of an indirection cycle.
                    p <- followInd result
                    setind self (if p == self then root else result)
                _ -> return ()
            return result
        Just _ -> specialise
withFusion _ _ _ specialise = specialise

-- | Record the arguments on the non-empty spine headed by @observe@.
-- The outermost application must be the whole body, since folding back
-- to the specialised function would also repeat any enclosing computation.
observe :: [Ptr] -> Eval ()
observe spine = do
    m <- get
    case fusion m of
        Just (Awaiting body x) | H.follow body (heap m) == last spine -> do
            args <- mapM arg spine
            forM_ (record x args) $ \pat -> do
                -- Reserve a cell for the function we are still specialising.
                (_, self) <- freshDummy
                modify $ \s -> s { fusion = Just (Recorded self x pat) }
        _ -> return ()

-- | At @nounroll@, replace the whole spine with a recursive call if it
-- matches the observation. Otherwise leave the stopped application intact.
foldBack :: [Ptr] -> Eval ()
foldBack spine = do
    m <- get
    case fusion m of
        Just (Recorded self x pat) -> do
            args <- mapM arg spine
            forM_ (match (heap m) x pat args) $ goap (last spine) self
        _ -> return ()

-- | Split the arguments around the dummy. The first argument is the
-- producer, which must be part of the fixed prefix.
record :: Ptr -> [Ptr] -> Maybe Pattern
record x args = do
    let (pre, rest) = break (== x) args
    _ : post <- pure rest
    guard (not (null pre))
    return (Pattern pre post)

-- | Return the argument that replaces @x@. It must reach @x@ and no other
-- dummy. All remaining arguments must be pointer-equal to the recorded
-- ones and reach no dummies in the current heap.
match :: H.Heap -> Ptr -> Pattern -> [Ptr] -> Maybe Ptr
match h x (Pattern pre post) args = do
    t : rest <- stripPrefix pre args
    guard (rest == post)
    guard (null (dummies h (pre ++ post)))
    guard (dummies h [t] == [x])
    return t

-- | Collect the distinct dummy cells reachable from the given roots.
dummies :: H.Heap -> [Ptr] -> [Ptr]
dummies h ps =
    [ p | i <- IS.toList (live ps h), let p = Ptr i, Dummy _ <- [H.lookup p h] ]
