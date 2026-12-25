{-# LANGUAGE QuasiQuotes #-}

-- | uBlacklistのtitleマッチを当てにしたルールたちです。
module Title (titlePattern) where

import Data.List qualified as L
import Data.Text qualified as T
import Himari
import Text.RawString.QQ (r)
import Type

titlePattern :: [Title]
titlePattern = [nullTitlePattern, redirectPattern, indexOfPattern, reputationPattern]

-- | タイトルが分からない場合この表現になるのですが、
-- おそらく日本のGoogle限定の処理なので、
-- 他の言語対応はコントリビュート待ちです。
nullTitlePattern :: Title
nullTitlePattern = Title [[r|^無題$|]]

-- | リダイレクトが発生したらよくこのタイトルになります。
-- おそらく日本のGoogleBot向け限定のよくある処理なので
-- 他の言語対応はコントリビュート待ちです。
redirectPattern :: Title
redirectPattern = Title [[r|^待つ。$|]]

-- | Debianなどのソフトウェアのディストリビューターのftpライクなリポジトリが存在していて、
-- その負荷軽減のためのミラーサイトは多数存在します。
-- そしてそこのトップに普通のブラウザでアクセスすると、
-- ApacheやNginxの自動生成indexが返されるのでインデックスされます。
-- その結果少しマイナーなソフトウェアについて調べると見ても何の役にも立たないミラーサイトが多数引っかかります。
-- 不幸な行き違いです。
-- 全て除去しても良いかもしれませんが、
-- 誤爆が怖いためまずはGNU/Linuxディストリビューション系に多く見られる特徴に絞ってみます。
indexOfPattern :: Title
indexOfPattern =
  let u = ('^' `T.cons`) <$> startIndexOfAsUrl
      a = ["^" <> p <> " \\/" <> d | p <- autoIndexOfPrefix, d <- startDir]
   in Title $ L.sort (u <> a)

-- | URLをそのまま表したようなタイトルです。
startIndexOfAsUrl :: [Text]
startIndexOfAsUrl =
  T.lines $
    T.strip
      [r|
ftp:\/\/ftp\.
ftp\/
https?:\/\/ftp\.
|]

-- | ブロック対象とするauto indexっぽいページのタイトルの開始部分です。
autoIndexOfPrefix :: [Text]
autoIndexOfPrefix =
  T.lines $
    T.strip
      [r|
Ftp
Ftp -
Index of
of
|]

-- | ブロック対象とするディレクトリの開始パスです。
startDir :: [Text]
startDir =
  T.lines $
    T.strip
      [r|
Linux
debian
ftp
gentoo
mirror
packages
pub
ubuntu
|]

-- | 「〇〇の評判は最悪?」のように不安を煽る疑問形で釣るアフィリエイト記事のタイトルです。
-- この手のサイトは量産されるので、
-- ホストを列挙するだけでは新しいサイトに追いつけません。
-- 「口コミ評判は最悪?」や「口コミ・評判は最悪?!」のような定型も拾うために、
-- 「評判」の前の文字は問いません。
-- タイトルの正規表現は誤爆したときの副作用が大きいので、
-- 直後に疑問符が続く形だけを対象にしています。
-- 「評判は最悪だった」のような断定形の体験記や報道は対象にしません。
-- 文字クラスの全角の疑問符は、
-- 実際のタイトルに現れる文字に一致させるためのデータなので、
-- 半角には置き換えられません。
reputationPattern :: Title
reputationPattern = Title [[r|評判は最悪[?？]|]]
