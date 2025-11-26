

module Password where

-- A tiny state-like monad to manage a password string.
-- I used a simple function type `String -> (a, String)` so we can
-- update and read the stored password as we chain operations.
newtype PwdOp a = PwdOp { runOp :: String -> (a, String) }

-- Replace the stored password with the given one.
-- I keep it simple: ignore the old value and return unit.
setPassword :: String -> PwdOp ()
setPassword p = PwdOp $ \_ -> ((), p)

-- Check if the provided password matches the stored one.
-- The stored state is not changed by this operation.
checkPassword :: String -> PwdOp Bool
checkPassword p = PwdOp $ \s -> (p == s, s)

-- Run a password operation starting from an empty password and
-- return only the result (ignore final stored password here).
runPwdOp :: PwdOp a -> a
runPwdOp (PwdOp f) = fst (f "")


-- Functor/Applicative/Monad instances so `do` notation works nicely.
-- They thread the stored password string through the computations.
instance Functor PwdOp where
    fmap f (PwdOp g) = PwdOp $ \s -> let (a, s') = g s in (f a, s')

instance Applicative PwdOp where
    pure a = PwdOp $ \s -> (a, s)
    (PwdOp ff) <*> (PwdOp fa) = PwdOp $ \s ->
        let (f, s1) = ff s
            (a, s2) = fa s1
        in (f a, s2)

instance Monad PwdOp where
    return = pure
    (PwdOp fa) >>= f = PwdOp $ \s ->
        let (a, s1) = fa s
            (PwdOp fb) = f a
        in fb s1






