#!/usr/bin/env node
/**
 * Prints the test locations (`<absolute spec path>:<line>`, one per line) that
 * shard `<current>` of `<total>` runs for a Playwright project, to pass to
 * `npx playwright test`.
 *
 * Playwright's own `--shard` hands each shard a contiguous run of tests, so
 * the slow tests of one spec file all land on the same shard and it finishes
 * minutes after the others. This deals the locations out round-robin instead,
 * so every spec file is spread across all shards.
 *
 * Usage: scripts/e2e-shard-locations.mjs <project> <current> <total>
 */
import { execFileSync } from "node:child_process";
import path from "node:path";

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

/** Every distinct `file:line` in listing order; tests generated in a loop share one. */
const locations = [];
const collectLocations = (suite) => {
  for (const spec of suite.specs) {
    const location = `${path.join(projectConfig.testDir, spec.file)}:${spec.line}`;
    if (!locations.includes(location)) {
      locations.push(location);
    }
  }
  for (const childSuite of suite.suites ?? []) {
    collectLocations(childSuite);
  }
};
for (const suite of report.suites) {
  collectLocations(suite);
}

const shardLocations = locations.filter(
  (_, locationIndex) => locationIndex % total === current - 1,
);
if (shardLocations.length === 0) {
  console.error(
    `Shard ${current} of ${total} has no tests: ${project} has ${locations.length} test locations`,
  );
  process.exit(1);
}
console.log(shardLocations.join("\n"));
