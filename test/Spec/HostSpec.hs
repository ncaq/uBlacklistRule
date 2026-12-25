module Spec.HostSpec (tests) where

import Data.Set qualified as Set
import Data.Text qualified as T
import Himari
import Host
import Network.HTTP.Simple
import Test.Sandwich
import Type

newtype Sites
  = Sites
  { items :: [Item]
  }
  deriving (Eq, Generic, Ord, Read, Show)
instance FromJSON Sites

newtype Item
  = Item
  { site_url :: Text
  }
  deriving (Eq, Generic, Ord, Read, Show)
instance FromJSON Item

hostGroups :: [HostGroup]
hostGroups = makeHostGroups

tests :: TopSpec
tests = describe "makeHostGroups" do
  describe "whiteList" do
    it "uBlacklist基準でブロックしていないか" do
      sequence_
        [ whiteList `shouldNotContainPredicate` (suffixOne `T.isSuffixOf`)
        | hostGroup <- hostGroups
        , suffixOne <- hostGroupFull hostGroup
        ]
    it "uBlock Origin基準でブロックしていないか" do
      sequence_
        [ whiteList `shouldNotContainPredicate` (infixOne `T.isInfixOf`)
        | hostGroup <- hostGroups
        , infixOne <- hostGroupInfix hostGroup
        ]
  it "Stack Exchangeが公式に運用しているホストをブロックしていないか" do
    stackExchangeSites <- liftIO getStackExchangeSites
    mapM_ (\hostGroup -> stackExchangeSites `shouldNotContain` hostGroupFull hostGroup) hostGroups
  it "Public Suffix Listのprivate sectionにあるホスティングサービスをまるごとブロックしていないか" do
    privateSuffixes <- liftIO getPrivatePublicSuffixes
    -- リストの取得や解釈に失敗して空の集合と照合していないことを、実在するルールで確かめます。
    -- `github.io`はそのままのルール、`*.compute.amazonaws.com`はワイルドカードのルールです。
    -- 個別のユーザのサイトである`example.github.io`はpublic suffixではありません。
    filter
      (isPublicSuffix privateSuffixes)
      ["github.io", "example.github.io", "example.compute.amazonaws.com"]
      `shouldBe` ["github.io", "example.compute.amazonaws.com"]
    concatMap (filter (isPublicSuffix privateSuffixes) . hostGroupFull) hostGroups `shouldBe` []

-- | ブロックしてはいけないホストたち。
whiteList :: [Text]
whiteList =
  [ "docs.ruby-lang.org" -- 一回誤爆した。
  , "segmentfault.com" -- 一見StackOverflowのコピーサイトにしか見えないが、一応内容はオリジナルらしい。
  , "www.citizensadvice.org.uk" -- イギリスの正常なサイトらしい。
  , "www.zhihu.com" -- 内容はオリジナルらしい。
  ]

-- | Stack Exchangeが公式に運用しているホスト一覧
-- [Usage of /sites [GET] - Stack Exchange API](https://api.stackexchange.com/docs/sites)
getStackExchangeSites :: IO [Text]
getStackExchangeSites = do
  let request =
        setRequestHeader
          "User-Agent"
          ["curl/7.81.1"]
          "https://api.stackexchange.com/2.3/sites?pagesize=10000"
  sites <- getResponseBody <$> httpJSON request
  return $ dropHttpsPrefix . site_url <$> items sites
 where
  dropHttpsPrefix url = fromMaybe url $ T.stripPrefix "https://" url

-- | Public Suffix Listのprivate sectionから作る、
-- public suffixかどうかの判定に使う集合です。
data PrivateSuffixes
  = PrivateSuffixes
  { exactRules :: Set Text
  -- ^ そのものがpublic suffixであるルールです。
  , wildcardBases :: Set Text
  -- ^ `*.X`の形のルールの`X`の集合です。
  -- これよりちょうど1ラベル多いホストがpublic suffixになります。
  , exceptions :: Set Text
  -- ^ `!Y`の形のルールの`Y`の集合です。
  -- このホストはpublic suffixではありません。
  }
  deriving (Eq, Ord, Read, Show)

-- | Public Suffix Listを取得してprivate sectionだけを取り出します。
-- [Public Suffix List](https://publicsuffix.org/list/)
getPrivatePublicSuffixes :: IO PrivateSuffixes
getPrivatePublicSuffixes =
  parsePrivateSuffixes . convert . getResponseBody
    <$> httpBS "https://publicsuffix.org/list/public_suffix_list.dat"

-- | ICANN sectionを捨てて、private sectionの行だけから集合を作ります。
-- ICANN sectionにはTLDや`com.au`のような公開された2次ドメインが載っていますが、
-- それらをまるごとブロックすることは`abuseLikelyTopLevelDomain`が意図して行っているので対象外です。
-- 守りたいのは`github.io`のようなホスティングサービスをまるごとブロックしないことです。
parsePrivateSuffixes :: Text -> PrivateSuffixes
parsePrivateSuffixes text =
  PrivateSuffixes
    { exactRules = Set.fromList [rule | rule <- rules, not $ any (`T.isPrefixOf` rule) ["*.", "!"]]
    , wildcardBases = Set.fromList $ mapMaybe (T.stripPrefix "*.") rules
    , exceptions = Set.fromList $ mapMaybe (T.stripPrefix "!") rules
    }
 where
  rules =
    [ rule
    | line <- dropWhile (not . T.isPrefixOf "// ===BEGIN PRIVATE DOMAINS===") $ T.lines text
    , -- ルールは行の最初の空白までです。
    rule : _ <- [T.words line]
    , not $ "//" `T.isPrefixOf` rule
    ]

-- | ホストがpublic suffixそのものかどうかを、Public Suffix Listの優先順位に従って判定します。
-- 例外ルールが最優先です。
isPublicSuffix :: PrivateSuffixes -> Text -> Bool
isPublicSuffix suffixes host
  | host `Set.member` suffixes.exceptions = False
  | host `Set.member` suffixes.exactRules = True
  | otherwise = T.drop 1 (T.dropWhile (/= '.') host) `Set.member` suffixes.wildcardBases
