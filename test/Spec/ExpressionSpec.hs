{-# LANGUAGE QuasiQuotes #-}

module Spec.ExpressionSpec (tests) where

import Expression
import Test.Sandwich
import Text.RawString.QQ (r)
import Type
import UBlacklist

tests :: TopSpec
tests = describe "expressionPattern" do
  -- Haskell側では正規表現を評価しないので、
  -- 検証済みの文字列から意図せず変わっていないことだけを確認します。
  -- 構文が正しいことと、どのホストに当たるかは、
  -- `ruleset-test/uBlacklist.test.ts`が上流のパーサを使って検証します。
  it "mirrorHostPatternが検証済みの式である" do
    mirrorHostPattern
      `shouldBe` Expression [r|host =~ /^mirrors?\d*[.-][^.]+\./ & !(host =~ /^mirror\.co\.uk\.?$/)|]
  it "式を書き換えずに1行のルールとして出力する" do
    toUBlacklistText (UBlacklistPatternExpression mirrorHostPattern)
      `shouldBe` [[r|host =~ /^mirrors?\d*[.-][^.]+\./ & !(host =~ /^mirror\.co\.uk\.?$/)|]]
