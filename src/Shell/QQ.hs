{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Compile-time @[cmd|...|]@ QuasiQuoter producing pure, Monad-agnostic 'Shell.Cmd.Cmd' values.
--
-- * Tokenizes at compile time; never spawns @\/bin\/sh -c@.
-- * Unquoted @{var...}@ tokens expand via 'ToArgs' (@[a]@, @Maybe a@, @NonEmpty a@ -> 0..N arguments).
-- * Single @{var}@, quoted, or in-word @{var}@ interpolations convert via 'ToArg' into strictly 1 argument.
-- * Escape literal braces with @{{@ and @}}@ (e.g. @{target}^{{commit}}@).
module Shell.QQ (
  cmd,
) where

import Data.Text qualified as Text
import Language.Haskell.TH (ExpQ, appE, listE, mkName, stringE, varE)
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Shell.Cmd (LexError (..), TemplatePart (..), TemplateToken (..), ToArg (..), ToArgs (..), lexTemplate, osFromText)
import Shell.Cmd qualified as Cmd

-- | Compile-time command QuasiQuoter.
--
-- @
-- [cmd|git fetch --no-tags -- {url} +refs/heads/{branch}:{target}|] :: Cmd
-- @
cmd :: QuasiQuoter
cmd =
  QuasiQuoter
    { quoteExp = compileCmdTemplate
    , quotePat = \_ -> fail "Shell.QQ.cmd cannot be used in patterns"
    , quoteType = \_ -> fail "Shell.QQ.cmd cannot be used in types"
    , quoteDec = \_ -> fail "Shell.QQ.cmd cannot be used in declarations"
    }

compileCmdTemplate :: String -> ExpQ
compileCmdTemplate raw =
  case lexTemplate raw of
    Left err -> fail ("Invalid [cmd|...|] template: " <> formatLexError err)
    Right [] -> fail "Invalid [cmd|...|] template: empty command"
    Right (progTok : argToks) -> do
      let progExp = compileProgramToken progTok
          argsExp = appE [|concat|] (listE (map compileArgToken argToks))
      [|Cmd.cmdOs $(progExp) $(argsExp)|]

compileProgramToken :: TemplateToken -> ExpQ
compileProgramToken (SpreadVar name) =
  fail ("Invalid [cmd|...|] template: spread interpolation '{" <> name <> "...}' cannot be used in program position")
compileProgramToken (CompoundToken parts) =
  compileCompoundParts parts

compileArgToken :: TemplateToken -> ExpQ
compileArgToken (SpreadVar name) =
  [|toArgs $(varE (mkName name))|]
compileArgToken (CompoundToken parts) =
  [|[$(compileCompoundParts parts)]|]

compileCompoundParts :: [TemplatePart] -> ExpQ
compileCompoundParts [] = [|mempty|]
compileCompoundParts [LitPart lit] =
  [|osFromText (Text.pack $(stringE (Text.unpack lit)))|]
compileCompoundParts [VarPart name] =
  [|toArg $(varE (mkName name))|]
compileCompoundParts parts =
  [|mconcat $(listE (map compilePart parts))|]
 where
  compilePart (LitPart lit) = [|osFromText (Text.pack $(stringE (Text.unpack lit)))|]
  compilePart (VarPart name) = [|toArg $(varE (mkName name))|]

formatLexError :: LexError -> String
formatLexError EmptyTemplate = "template is empty"
formatLexError (UnclosedQuote q) = "unclosed quote: " <> [q]
formatLexError UnclosedBrace = "unclosed '{' interpolation (use '{{' for a literal brace)"
formatLexError StrayCloseBrace = "stray '}' outside interpolation (use '}}' for a literal brace)"
formatLexError EmptyInterpolation = "empty '{}' interpolation"
formatLexError (InvalidIdentifier name) = "invalid Haskell variable identifier inside interpolation: " <> show name
formatLexError (SpreadInCompoundToken name) =
  "spread interpolation '{" <> name <> "...}' must be a standalone unquoted token"
