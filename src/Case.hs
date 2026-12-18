-- | The workload's textual case format.
--
-- A case is one s-expression: a tree is @(T c l k v r)@ with the empty
-- tree written @E@ and the color as a bare atom (@R@ or @B@), and a
-- property input is its components space-separated, e.g.
-- @((T B E 0 0 E) 1 0)@ for InsertValid's @(t, k, v)@. This is the format
-- of the @witnesses@ in etna.toml, of what the strategies'
-- counterexamples are normalized to, and of what the @rbt-serialized@
-- runner (the @test@ capability) reads back.
--
-- The parser also accepts the renderings Haskell's @show@ produces, so
-- nothing breaks if a raw @show@ slips through: tuple components
-- comma-separated, the empty tree as @(E)@, and the colors as @(R)@/@(B)@.
module Case
  ( Sexp (..),
    parseOne,
    parseMany,
    render,
    showToCase,
  )
where

import Data.Char (isSpace)

data Sexp = Atom String | List [Sexp]
  deriving (Eq, Show)

-- | Parse exactly one datum, with nothing after it.
parseOne :: String -> Maybe Sexp
parseOne s = case parseMany s of
  Just [sx] -> Just sx
  _ -> Nothing

-- | Parse a whole input (e.g. the @(s1 s2 ...)@ list the @test@ step
-- receives, or a single case) into its data.
parseMany :: String -> Maybe [Sexp]
parseMany s = case toks s of
  Nothing -> Nothing
  Just ts -> case datums ts of
    Just (xs, []) -> Just xs
    _ -> Nothing

-- | Render canonically: space-separated lists, the empty tree as @E@ and
-- the colors as bare atoms.
render :: Sexp -> String
render (Atom a) = a
render (List [Atom a]) | a `elem` ["E", "R", "B"] = a
render (List xs) = "(" ++ unwords (map render xs) ++ ")"

-- | Normalize a strategy's counterexample (Haskell @show@ output) into
-- the canonical case format, so it can be replayed by @rbt-serialized@.
-- Anything unparseable is returned unchanged.
showToCase :: String -> String
showToCase s
  | null s = s
  | otherwise = case parseOne (stripJust s) of
      Just sx -> render sx
      Nothing -> s
  where
    -- LeanCheck shows the failing input as a `Maybe`.
    stripJust t = case drop 5 t of
      rest@('(' : _) -> rest
      _ -> t

----------

data Tok = Open | Close | Sym String

-- Commas count as separators: `show` renders tuples with them.
sep :: Char -> Bool
sep c = isSpace c || c == ','

symChar :: Char -> Bool
symChar c = not (sep c) && c `notElem` "()"

toks :: String -> Maybe [Tok]
toks [] = Just []
toks (c : cs)
  | sep c = toks cs
  | c == '(' = (Open :) <$> toks cs
  | c == ')' = (Close :) <$> toks cs
  | otherwise = case span symChar (c : cs) of
      (sym, rest) -> (Sym sym :) <$> toks rest

-- All data in the token stream; Nothing on a stray closing paren.
datums :: [Tok] -> Maybe ([Sexp], [Tok])
datums [] = Just ([], [])
datums ts@(Close : _) = Just ([], ts)
datums (t : ts) = do
  (sx, ts') <- datum t ts
  (xs, ts'') <- datums ts'
  pure (sx : xs, ts'')

datum :: Tok -> [Tok] -> Maybe (Sexp, [Tok])
datum (Sym s) ts = Just (Atom s, ts)
datum Open (Close : ts) = Just (List [], ts)
datum Open ts = do
  (xs, ts') <- elems ts
  pure (List xs, ts')
datum Close _ = Nothing

elems :: [Tok] -> Maybe ([Sexp], [Tok])
elems [] = Nothing
elems (Close : ts) = Just ([], ts)
elems (t : ts) = do
  (sx, ts') <- datum t ts
  (xs, ts'') <- elems ts'
  pure (sx : xs, ts'')
