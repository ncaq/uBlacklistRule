module Run (run) where

import Expression
import Himari
import Host
import Title
import Type
import UBlacklist
import UBlockOrigin

run :: (MonadIO m) => m ()
run = do
  let hostGroups = makeHostGroups
  writeUBlacklistTxt $
    (UBlacklistPatternTitle <$> titlePattern)
      <> (UBlacklistPatternExpression <$> expressionPattern)
      <> (UBlacklistPatternHostGroup <$> hostGroups)
  writeUBlockOriginTxt hostGroups
