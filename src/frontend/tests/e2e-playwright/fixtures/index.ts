import { mergeTests } from "@playwright/test";
import { test as inertWorkaroundTest } from "./inertWorkaround";
import { test as identityTest } from "./identity";
import { test as openIdTest } from "./openid";
import { test as ssoTest } from "./sso";
import { test as authorizeTest } from "./authorize";
import { test as attributeConsentViewTest } from "./attributeConsentView";
import { test as recoveryPageTest } from "./recoveryPage";
import { test as managePageTest } from "./managePage";
import { test as manageAccessPageTest } from "./manageAccessPage";
import { test as manageRecoveryPageTest } from "./manageRecoveryPage";
import { test as emailRecoveryTest } from "./emailRecovery";
import { test as verifiedEmailTest } from "./verifiedEmail";
import { test as cliTest } from "./cli";
import { test as mcpTest } from "./mcp";
import { test as testAppTest } from "./testApp";
import { test as appleTest } from "./apple";
import { test as authorizeScreensTest } from "./authorizeScreens";
import { test as canisterCallsTest } from "./canisterCalls";
import { test as scriptedAppTest } from "./scriptedApp";
import { test as redirectAppTest } from "./redirectApp";

export const test = mergeTests(
  inertWorkaroundTest,
  identityTest,
  openIdTest,
  ssoTest,
  authorizeTest,
  attributeConsentViewTest,
  recoveryPageTest,
  managePageTest,
  manageAccessPageTest,
  manageRecoveryPageTest,
  emailRecoveryTest,
  verifiedEmailTest,
  cliTest,
  mcpTest,
  testAppTest,
  appleTest,
  authorizeScreensTest,
  canisterCallsTest,
  scriptedAppTest,
  redirectAppTest,
);
