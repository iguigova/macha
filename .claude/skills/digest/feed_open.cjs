// Opens the LinkedIn feed in headless Chrome, signed in with a saved login,
// and prints what feed_read.js returns. linkedin_read.sh runs it:
//   node feed_open.cjs <login state file> <feed_read.js>
const { readFileSync } = require('node:fs');
const { chromium } = require('playwright');

const FEED = 'https://www.linkedin.com/feed/';
const WALL = /^\/(login|authwall|checkpoint|uas)\b/;

const refuseWall = (url) => {
  if (WALL.test(new URL(url).pathname)) throw new Error(`LinkedIn login wall at ${new URL(url).pathname}`);
};

const readFeed = async (browser, state, script) => {
  const context = await browser.newContext({ storageState: state });
  const page = await context.newPage();
  await page.goto(FEED, { waitUntil: 'domcontentloaded', timeout: 60_000 });
  refuseWall(page.url());
  const feed = await page.evaluate(`(${readFileSync(script, 'utf8')})()`);
  refuseWall(feed.url);
  return feed;
};

const main = async ([state, script]) => {
  const browser = await chromium.launch({ channel: 'chrome' });
  try {
    console.log(JSON.stringify(await readFeed(browser, state, script), null, 1));
  } finally {
    await browser.close();
  }
};

main(process.argv.slice(2)).catch((err) => {
  console.error(err.message.split('\n')[0]);
  process.exitCode = 1;
});
