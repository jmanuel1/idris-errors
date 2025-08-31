module Main

import Control.Monad.Error.Interface
import Profile
import System.File

%default total

-- https://www.baeldung.com/java-exceptions-performance
%spec monadError, m
throwAndCatchException, throwFromDeepStack, catchFromDeepStack : {auto monadError : MonadError () m} -> Nat -> (() -> m ()) -> m Nat
throwAndCatchException 0 _ = pure 0
throwAndCatchException (S n) blackhole = do
  catchError (throwError ()) blackhole
  S <$> throwAndCatchException n blackhole

throwFromDeepStack 0 _ = throwError ()
throwFromDeepStack (S depth) blackhole = S <$> throwFromDeepStack depth blackhole

catchFromDeepStack depth blackhole =
  catchError (throwFromDeepStack depth blackhole) (blackhole >=> const (pure depth))

record DoubleCont r e a where
  constructor DC
  runDC : (e -> r) -> (a -> r) -> r

Functor (DoubleCont r e) where
  map f (DC xCC) = DC $ \fail, succ => xCC fail (succ . f)

Applicative (DoubleCont r e) where
  pure x = DC $ \fail, succ => succ x
  DC fCC <*> DC xCC = DC $ \fail, succ => fCC fail $ \f => xCC fail (succ . f)

Monad (DoubleCont r e) where
  DC aCC >>= f = DC $ \fail, succ => aCC fail $ \a => runDC (f a) fail succ
  join (DC maCC) = DC $ \fail, succ => maCC fail $ \(DC aCC) => aCC fail succ

MonadError e (DoubleCont r e) where
  throwError e = DC $ \fail, succ => fail e
  catchError (DC aCC) handler = DC $ \fail, succ => aCC (\e => runDC (handler e) fail succ) succ

LIMIT : Nat
LIMIT = 10000000

bench : Benchmark Void
bench = Group "error monads" [
  Group "repeated throwing error" [
    Single "either monad" (singlePure (\_ => Right $ throwAndCatchException {m = Either ()} LIMIT pure)),
    Single "double-barrelled cont monad" (singlePure (\_ => Right $ runDC (throwAndCatchException {m = DoubleCont _ ()} LIMIT pure) Left Right)),
    Single "double-barrelled cont monad, pre-computed" (let comp = runDC (throwAndCatchException {m = DoubleCont (Either () Nat) ()} LIMIT pure) in singlePure (\_ => Right $ comp Left Right))
  ],
  Group "catching deeply thrown error" [
    Single "either monad" (singlePure (\_ => Right $ catchFromDeepStack {m = Either ()} LIMIT pure)),
    Single "double-barrelled cont monad" (singlePure (\_ => Right $ runDC (catchFromDeepStack {m = DoubleCont _ ()} LIMIT pure) Left Right)),
    Single "double-barrelled cont monad, pre-computed" (let comp = runDC (catchFromDeepStack {m = DoubleCont (Either () Nat) ()} LIMIT pure) in singlePure (\_ => Right $ comp Left Right))
  ]
]

main : IO ()
main = do
  runDefault (const True) Table show bench
