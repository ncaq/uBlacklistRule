{-# LANGUAGE QuasiQuotes #-}

-- | uBlacklistの式(expression)を当てにしたルールたちです。
-- [Advanced features | uBlacklist](https://ublacklist.github.io/docs/advanced-features)
module Expression (expressionPattern, mirrorHostPattern) where

import Text.RawString.QQ (r)
import Type

expressionPattern :: [Expression]
expressionPattern = [mirrorHostPattern]

-- | ホストの先頭のラベルが`mirror`であるミラーサイトです。
-- `mirror.example.com`や`mirrors.example.com`や`mirror1.example.com`や`mirror-jp.example.com`のような形を対象にします。
--
-- `Title.indexOfPattern`はタイトルが自動生成インデックスの形をしているものしか拾えないので、
-- 通常のページを返すミラーサイトはホストで拾います。
--
-- 他のルールと違ってホストを列挙せずに正規表現を使っています。
-- `mirror`の後ろに来る組織のドメインは無数にあり、
-- 規則的に生成して列挙することが出来ないためです。
--
-- URL全体ではなく`host`変数に先頭一致で当てることで、
-- パスやクエリに`mirror`を含むだけの通常のページを巻き込まないようにしています。
-- `mirror`の直後には数字か区切りを要求して、
-- `mirrorless.example.com`のような別の単語を除外しています。
-- 区切りが`.`の場合は後ろにラベルを2つ以上要求して、
-- `mirror.xyz`のような2ラベルのドメインを除外しています。
-- 区切りが`-`の場合は後ろのラベルは1つで足りるので、
-- `mirror-foo.com`のような2ラベルのドメインも意図して対象にしています。
--
-- `mirror.co.uk`はイギリスの新聞であるDaily Mirrorのドメインなので除外しています。
-- 購読ルールにunblockのルールを書くと他の購読ルールによるブロックまで打ち消してしまうので、
-- 式の中の否定で除外しています。
--
-- `mirror.co.jp`や`mirror.org.uk`のように2ラベルの公開サフィックスの直下に登録されたドメインは、
-- `mirror.example.com`のようなサブドメインと正規表現では見分けられないので、
-- `mirror.xyz`と違って対象になってしまいます。
-- ミラーサイトではないものが見つかったら、
-- `mirror.co.uk`と同じように式の中の否定に足してください。
mirrorHostPattern :: Expression
mirrorHostPattern = Expression [r|host =~ /^mirrors?\d*[.-][^.]+\./ & !(host =~ /^mirror\.co\.uk\.?$/)|]
