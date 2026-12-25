module Type where

import Himari

-- | uBlacklistのパターンに複数種類を渡すための直和型です。
data UBlacklistPattern
  = UBlacklistPatternHostGroup HostGroup
  | UBlacklistPatternTitle Title
  | UBlacklistPatternExpression Expression
  deriving (Eq, Ord, Read, Show)

-- | ホストのひとまとまりです。
data HostGroup
  = HostGroup
  { hostGroupFull :: [Text]
  -- ^ ホストをシンプルに全体を表したものです。
  -- 冗長。
  -- うまく取り扱ってくれるuBlacklist向け。
  , hostGroupInfix :: [Text]
  -- ^ ホストをなるべく簡潔にinfixで表したものです。
  -- uBlock Originなどデータ量が多いと処理できないもの向け。
  }
  deriving (Eq, Ord, Read, Show)

-- | 正規表現パターンを表します。
-- Haskell側で処理するわけではないので弱い表現に留まっています。
newtype Title = Title [Text]
  deriving (Eq, Ord, Read, Show)

-- | uBlacklistの式(expression)を1行のルールとしてそのまま表します。
-- Haskell側で処理するわけではないので弱い表現に留まっています。
newtype Expression = Expression Text
  deriving (Eq, Ord, Read, Show)
