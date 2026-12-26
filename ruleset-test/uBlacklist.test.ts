import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { test } from "node:test";

import { Ruleset } from "@ublacklist/ruleset";

const ruleset = new Ruleset(await readFile(new URL("../uBlacklist.txt", import.meta.url), "utf8"));

const isHostExpression = (rule: string): boolean => rule.startsWith("host =~ ");

// 他のルールによるブロックで偶然通ることを防ぐため、
// ルール全体の判定ではなく、式の行が一致したかどうかを見ます。
const isBlockedByHostExpression = (url: string): boolean =>
  ruleset
    .exec({ url })
    .some(({ lineNumber, action }) => action.type === "block" && isHostExpression(ruleset.get(lineNumber) ?? ""));

const blockedUrls = [
  "https://mirror.example.com/",
  "https://mirrors.edge.example.org/",
  "https://mirror1.example.com/",
  "https://mirror-jp.example.co.jp/",
  "https://MIRROR.Example.COM:8443/",
  "https://mirror.example.com./",
  "https://mirrors.kernel.org/",
  // 区切りが`-`なら2ラベルのドメインも対象です。
  "https://mirror-services.net/",
  "https://mirror-foo.com/",
  // 公開サフィックスの直下のドメインはサブドメインと見分けられないので対象になります。
  "https://mirror.co.jp/",
];

const notBlockedUrls = [
  // イギリスの新聞です。
  "https://mirror.co.uk/",
  "https://mirror.co.uk./",
  "https://www.mirror.co.uk/",
  // 区切りが`.`の2ラベルのドメインは対象外です。
  "https://mirror.xyz/",
  "https://mirror.com/",
  // `mirror`で始まる別の単語や、先頭のラベルではない`mirror`は対象外です。
  "https://mirrorless.example.com/",
  "https://mirroring.example.com/",
  "https://notmirror.example.com/",
  "https://www.mirror.example.com/",
  // ホスト以外に含まれる`mirror`は対象外です。
  "https://example.com/mirror/foo",
  "https://example.com/?url=https://mirror.example.com/",
  // ブロックしてはいけない通常のサイトです。
  "https://docs.ruby-lang.org/",
  "https://segmentfault.com/",
  "https://www.citizensadvice.org.uk/",
  "https://www.zhihu.com/",
  "https://stackoverflow.com/",
];

test("ホストへの式のルールが1行だけある", () => {
  assert.equal([...ruleset].filter(isHostExpression).length, 1);
});

for (const url of blockedUrls) {
  test(`式でブロックする: ${url}`, () => {
    assert.ok(isBlockedByHostExpression(url));
  });
}

for (const url of notBlockedUrls) {
  test(`式でブロックしない: ${url}`, () => {
    assert.ok(!isBlockedByHostExpression(url));
  });
}
