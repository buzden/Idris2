import Language.Reflection

%language ElabReflection
%default total

-- each bind reuses the whole tail
build : Nat -> List Nat -> Elab Nat
build Z entries = pure (length entries)
build (S n) entries = do
  entries' <- pure (n :: entries)
  build n entries'

size : Nat
size = %runElab build 2000 []

main : IO ()
main = printLn size
