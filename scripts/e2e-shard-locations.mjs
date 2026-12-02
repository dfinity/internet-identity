#!/usr/bin/env node
/**
 * Prints the test locations (`<absolute spec path>:<line>`, one per line) that
 * shard `<current>` of `<total>` runs for a Playwright project, to pass to
 * `npx playwright test`.
 *
 * Playwright's own `--shard` hands each shard a contiguous run of tests, so
 * the slow tests of one spec file all land on the same shard and it finishes
 * minutes after the others. This spreads the locations instead: each goes, in
 * listing order and heaviest first, to the shard with the least weight so far.
 * A location weighs 1, or `SLOW_TEST_WEIGHT` when a test at it is tagged
 * `SLOW_TEST_TAG`, so a shard holding a slow test gets fewer others.
 *
 * Usage: scripts/e2e-shard-locations.mjs <project> <current> <total>
 */
import { execFileSync } from "node:child_process";
import path from "node:path";

/**
 * The tag of a test that runs for 40s or more, declared by ending its title
 * with ` @slow`. The JSON listing reports tags without the `@`.
 */
const SLOW_TEST_TAG = "slow";

/**
 * How many ordinary tests a `SLOW_TEST_TAG` test weighs. The typical test runs
 * for about 10s and the slow ones for 40 to 160s; weighing every slow test as
 * the slowest leaves each with a shard almost to itself.
 */
const SLOW_TEST_WEIGHT = 10;

const [project, currentArg, totalArg] = process.argv.slice(2);
const current = Number(currentArg);
const total = Number(totalArg);
if (
  project === undefined ||
  !Number.isInteger(current) ||
  !Number.isInteger(total) ||
  current < 1 ||
  current > total
) {
  console.error(
    "Usage: scripts/e2e-shard-locations.mjs <project> <current> <total>, with 1 <= current <= total",
  );
  process.exit(1);
}

const report = JSON.parse(
  execFileSync(
    "npx",
    ["playwright", "test", "--list", "--reporter=json", `--project=${project}`],
    { encoding: "utf8", maxBuffer: 64 * 1024 * 1024 },
  ),
);
if (report.errors.length > 0) {
  console.error(JSON.stringify(report.errors, undefined, 2));
  process.exit(1);
}

const projectConfig = report.config.projects.find(
  (projectEntry) => projectEntry.name === project,
);
if (projectConfig === undefined) {
  console.error(`No Playwright project named ${project}`);
  process.exit(1);
}

/**
 * The weight of every distinct `file:line`, in listing order: the sum of the
 * weights of its tests, since the tests a loop generates share one location
 * and all run with it.
 */
const locationWeights = new Map();
const collectLocations = (suite) => {
  for (const spec of suite.specs) {
    const location = `${path.join(projectConfig.testDir, spec.file)}:${spec.line}`;
    const specWeight = spec.tags.includes(SLOW_TEST_TAG) ? SLOW_TEST_WEIGHT : 1;
    locationWeights.set(
      location,
      (locationWeights.get(location) ?? 0) + specWeight,
    );
  }
  for (const childSuite of suite.suites ?? []) {
    collectLocations(childSuite);
  }
};
for (const suite of report.suites) {
  collectLocations(suite);
}

const shardWeights = Array.from({ length: total }, () => 0);
const shardLocations = [];
const locationsHeaviestFirst = [...locationWeights].sort(
  ([, firstWeight], [, secondWeight]) => secondWeight - firstWeight,
);
for (const [location, weight] of locationsHeaviestFirst) {
  const lightestShardIndex = shardWeights.indexOf(Math.min(...shardWeights));
  shardWeights[lightestShardIndex] += weight;
  if (lightestShardIndex === current - 1) {
    shardLocations.push(location);
  }
}
if (shardLocations.length === 0) {
  console.error(
    `Shard ${current} of ${total} has no tests: ${project} has ${locationWeights.size} test locations`,
  );
  process.exit(1);
}
console.log(shardLocations.join("\n"));
