-- |
-- A t'Data.CharSet.CharSet' is an efficient representation of a set of 'Char's.
--
-- @CharSet@s are accepted by some functions such as
-- @Regex.Text.'Regex.Text.manyTextOf'@ and
-- @Regex.Text.'Regex.List.manyStringOf'@.
--
-- It is recommended to import this module qualified to avoid name conflicts
-- with functions from the Prelude.
--
-- == String literal syntax
--
-- On GHC 10.0 and above, the
-- [@QualifiedStrings@](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/qualified_strings.html)
-- extension can be enabled to create @CharSet@s using string literal syntax.
--
-- @
-- {-# LANGUAGE QualifiedStrings #-}
--
-- import qualified Data.CharSet as CS
--
-- vowels :: CS.CharSet
-- vowels = CS."aeiou"
-- @
--
-- The [@OverloadedStrings@](https://ghc.gitlab.haskell.org/ghc/doc/users_guide/exts/overloaded_strings.html)
-- extension can also be used.
--
-- @
-- {-# LANGUAGE OverloadedStrings #-}
--
-- import qualified Data.CharSet as CS
-- 
-- vowels :: CS.CharSet
-- vowels = "aeiou"
-- @
--
module Data.CharSet
  (
    -- * The @CharSet@ type
    CS.CharSet

    -- * @CharSet@ operations
    -- $ops
  , CS.singleton
  , CS.fromRange
  , CS.fromList
  , CS.fromRanges
  , CS.insert
  , CS.insertRange
  , CS.delete
  , CS.deleteRange
  , CS.map
  , CS.not
  , CS.union
  , CS.difference
  , CS.intersection
  , CS.member
  , CS.notMember
  , CS.elems
  , CS.ranges

    -- * Commonly used @CharSet@s
  , CS.empty
  , CSets.digit
  , CSets.word
  , CSets.space
  , CSets.ascii
  , CSets.asciiAlpha
  , CSets.asciiUpper
  , CSets.asciiLower

    -- * For @QualifiedStrings@
  , CS.fromString

    -- * Testing
  , CS.valid
  ) where

import qualified Regex.Internal.CharSet as CS
import qualified Regex.Internal.CharSets as CSets

-- $ops
--
-- The documentation below uses the following variables:
--
-- * \(n\) for the number of @Char@ ranges
-- * \(s\) for the number of @Char@s
-- * \(C\) for the maximum bits in a @Char@, i.e. 21
-- * \(n\), \(m\) for the number of @Char@ ranges in the first and second sets
--   respectively, for functions taking two sets
