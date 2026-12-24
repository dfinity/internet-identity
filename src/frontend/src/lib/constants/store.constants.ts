export const storeLocalStorageKey = {
  LastUsedIdentities: "ii-last-used-identities",
  Locale: "ii-locale",
  CliAccess: "ii-cli-access",
  AccessLevel: "ii-access-level",
  NotificationDeclines: "ii-notification-declines",
  McpLocalServerNotice: "ii-mcp-local-server-notice",
} as const;

export const storeSessionStorageKey = {
  SignedInAccounts: "ii-signed-in-accounts",
} as const;

export type StoreLocalStorageKey =
  (typeof storeLocalStorageKey)[keyof typeof storeLocalStorageKey];
