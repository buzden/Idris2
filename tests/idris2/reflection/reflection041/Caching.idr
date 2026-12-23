module Caching

import Language.Reflection

%language ElabReflection

step : Bool -> Bool
step x = not x

namespace Hidden
  export
  step' : Bool -> Bool
  step' x = not x

example : Elab Unit
example = do
  xs <- pure $ Just $ step False
  logSugaredTerm "sharing" 0 "bound" !(quote xs)
  logSugaredTerm "sharing" 0 "nested" !(quote (xs, xs))
  xs' <- pure $ Just $ step' False
  logSugaredTerm "sharing" 0 "bound'" !(quote xs')
  logSugaredTerm "sharing" 0 "nested'" !(quote (xs', xs'))

  ys : Maybe Bool <- check `(Just $ step False)
  logSugaredTerm "sharing" 0 "checked" !(quote ys)
  ys' : Maybe Bool <- check `(Just $ step' False)
  logSugaredTerm "sharing" 0 "checked'" !(quote ys')

  logSugaredTerm "sharing" 0 "literal" !(quote $ Just $ step False)
  let zs = Just $ step False
  logSugaredTerm "sharing" 0 "let" !(quote zs)

  logSugaredTerm "sharing" 0 "literal'" !(quote $ Just $ step' False)
  let zs = Just $ step' False
  logSugaredTerm "sharing" 0 "let'" !(quote zs)

%runElab example
