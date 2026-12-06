{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TemplateHaskell #-}

module Language.Nix.Binding ( Binding, binding, inherit, inheritFrom, localName, reference ) where

import Control.DeepSeq
import Control.Lens
import Data.String
import GHC.Generics ( Generic )
import Language.Nix.Identifier
import Language.Nix.Path
import Test.QuickCheck
import Text.Parsec.Class as P
import Text.PrettyPrint.HughesPJClass as PP

-- $setup
-- >>> :set -XOverloadedStrings
-- >>> import Text.PrettyPrint.HughesPJClass (pPrint)

-- | A 'Binding' represents an 'Identifier' that refers to some other 'Path':
--
-- >>> "foo = bar" :: Binding
-- Bind (Identifier "foo") (Path [Identifier "bar"])
--
-- If the 'Identifier' and the last element of the 'Path' it is bound to are the
-- same, the corresponding 'Binding' equates to a Nix @inherit@ expression.
--
-- >>> "inherit (foo.bar) abc" :: Binding
-- Bind (Identifier "abc") (Path [Identifier "foo",Identifier "bar",Identifier "abc"])
--
-- 'Binding's can also represent plain @inherit foo;@ expressions (if the 'Path'
-- only has a single element), see 'inherit'.

declareLenses [d| data Binding = Bind { localName :: Identifier, reference :: Path }
                    deriving (Show, Eq, Ord, Generic)
              |]

binding :: Iso' Binding (Identifier,Path)
binding = iso (\(Bind l r) -> (l,r)) (uncurry Bind)

-- | @inheritFrom p i@ binds @i@ to @p.i@ (i.e. @i@ is appended to the 'Path' @p@).
-- This results in a 'Binding' that renders as the expected corresponding @inherit@
-- Nix expression:
--
-- >>> pPrint (inheritFrom "foo.bar" "abc")
-- inherit (foo.bar) abc
inheritFrom :: Path -> Identifier -> Binding
inheritFrom p i = binding # (i, path # (p ^. path ++ [i]))

-- | @inherit i@ binds @i@ to @i@ in the enclosing scope which renders as a
-- plain Nix @inherit@ expression.
--
-- >>> pPrint (inherit "abc")
-- inherit abc
inherit :: Identifier -> Binding
inherit i = binding # (i, path # [i])

instance NFData Binding where
  rnf (Bind l r) = l `deepseq` rnf r

instance Arbitrary Binding where
  arbitrary = review binding <$> arbitrary

instance CoArbitrary Binding

instance Pretty Binding where
  pPrint b = case (init ps, last ps) of
               ([], i') -> if i == i'
                              then text "inherit" <+> pPrint i'
                              else pPrint i <+> equals <+> pPrint p
               (p', i') -> if i == i'
                              then text "inherit" <+> parens (pPrint (path # p')) <+> pPrint i'
                              else pPrint i <+> equals <+> pPrint p

          where
            (i, p) = view binding b
            ps = view path p

instance HasParser Binding where
  parser = try parseInherit <|> parseAssignment

instance IsString Binding where
  fromString = parse "Language.Nix.Binding.Binding"

parseAssignment :: CharParser st tok m Binding
parseAssignment = do l <- spaces >> parser
                     _ <- spaces >> P.char '='
                     r <- spaces >> parser
                     return (binding # (l,r))

parseInherit :: CharParser st tok m Binding
parseInherit = do _ <- spaces >> P.string "inherit" >> lookAhead (P.space <|> P.char '(')
                  p <- option [] $ try $ between (spaces >> P.char '(')
                                                 (spaces >> P.char ')')
                                                 (spaces >> view path <$> parser)
                  i <- spaces >> parser
                  return $ if null p then inherit i else inheritFrom (path # p) i
