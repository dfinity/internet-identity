<script lang="ts">
  import type { LayoutProps } from "./$types";
  import { channelErrorStore, channelStore } from "$lib/stores/channelStore";
  import { authorizeScreenStore } from "$lib/stores/authorizeScreen.store";
  import {
    authorizationContextStore,
    authorizationStore,
    authorizedStore,
  } from "$lib/stores/authorization.store";
  import { authorizationPromptStore } from "$lib/stores/authorization.store";
  import { resolvePromptParams, stripPromptParams } from "./promptParams";
  import { lastUsedIdentitiesStore } from "$lib/stores/last-used-identities.store";
  import { forgetIdentity } from "$lib/stores/session-delegation.store";
  import { authenticationStore } from "$lib/stores/authentication.store";
  import { goto } from "$app/navigation";
  import { toaster } from "$lib/components/utils/toaster";
  import { handleError } from "$lib/components/utils/error";
  import { sessionStore } from "$lib/stores/session.store";
  import { t } from "$lib/stores/locale.store";
  import { analytics } from "$lib/utils/analytics/analytics";
  import { throwCanisterError } from "$lib/utils/utils";
  import { AuthLastUsedFlow } from "$lib/flows/authLastUsedFlow.svelte";
  import { ManageHandoffFlow } from "$lib/flows/manageHandoffFlow.svelte";
  import { AuthWizard } from "$lib/components/wizards/auth";
  import type { AuthMode } from "$lib/flows/authFlow.svelte";
  import ManageHandoff from "$lib/components/ui/ManageHandoff.svelte";
  import ChannelError from "$lib/components/ui/ChannelError.svelte";
  import Header from "$lib/components/layout/Header.svelte";
  import Footer from "$lib/components/layout/Footer.svelte";
  import Dialog from "$lib/components/ui/Dialog.svelte";
  import Popover from "$lib/components/ui/Popover.svelte";
  import IdentitySwitcher from "$lib/components/ui/IdentitySwitcher.svelte";
  import ManageIdentities from "$lib/components/ui/ManageIdentities.svelte";
  import Avatar from "$lib/components/ui/Avatar.svelte";
  import { ChevronDownIcon, UserIcon } from "@lucide/svelte";
  import { authorizeAddedIdentity } from "./addIdentity";

  const { children }: LayoutProps = $props();

  // --- Flow detection (captured once, not reactive to URL changes) ---
  const flow = (() => {
    const url = new URL(window.location.href);
    const hasOpenid = url.searchParams.has("openid");
    const hasSso = url.searchParams.has("sso");
    if (hasOpenid && hasSso) {
      // `?openid=` and `?sso=` pick mutually exclusive 1-click entry
      // points; combining them is a misconfigured sign-in URL. Render
      // the channel-error view directly without trying to establish a
      // channel — the dapp side hasn't picked an entry point either.
      return "error" as const;
    }
    if (hasOpenid) {
      return "openid-init" as const;
    }
    if (hasSso) {
      return "sso-init" as const;
    }
    if (url.searchParams.get("flow") === "openid-resume") {
      return "openid-resume" as const;
    }
    return "normal" as const;
  })();

  // Set before the channel is established, so the delegation handler has the prompt
  // context by the time a request arrives.
  authorizationPromptStore.set(
    resolvePromptParams(
      new URL(window.location.href),
      flow === "openid-resume",
    ),
  );
  stripPromptParams();

  // --- Channel establishment ---
  $effect.pre(() => {
    if (flow === "error") {
      channelErrorStore.set("invalid-request");
      return;
    }
    if (flow === "openid-init" || flow === "sso-init") {
      // Same lifecycle as direct OpenID 1-click: the page is going to
      // redirect away to the IdP and come back, so the channel is
      // established in `pending` mode and resumed via
      // `ii-pending-channel-origin` after the JWT round-trip.
      channelStore.establish({ pending: true });
    } else if (flow === "openid-resume") {
      const pendingOrigin = sessionStorage.getItem("ii-pending-channel-origin");
      const resumeToken =
        sessionStorage.getItem("ii-pending-channel-resume-token") ?? undefined;
      if (pendingOrigin !== null) {
        channelStore.establish({ allowedOrigin: pendingOrigin, resumeToken });
      } else {
        channelErrorStore.set("connection-closed");
      }
    } else {
      channelStore.establish();
    }
  });

  // --- Unsupported browser redirect ---
  $effect(() => {
    if ($channelErrorStore === "unsupported-browser") {
      void goto("/unsupported");
    }
  });

  // --- Rendering gates ---
  const hasError = $derived(
    $channelErrorStore !== undefined &&
      $channelErrorStore !== "unsupported-browser",
  );
  const isReady = $derived.by(() => {
    if (hasError) {
      return false;
    }
    if (flow === "normal") {
      return $authorizationStore !== undefined;
    }
    // OpenID/SSO 1-click flows gate on channel establishment
    return $channelStore !== undefined;
  });
  // Whether the user signs in on the regular screens, which also follow a 1-click sign-in
  // that failed or was canceled.
  const isRegularFlow = $derived($authorizationStore?.flow?.type === "regular");
  // The screens that ask something keep the header, so the user can switch identities
  // or sign out before answering, and a held screen keeps what it was shown with.
  const showHeaderFooter = $derived.by(() => {
    if (!isReady) {
      return false;
    }
    switch ($authorizeScreenStore.type) {
      case "sign-in":
        return (
          isRegularFlow && $authorizationStore?.effectiveOrigin !== undefined
        );
      case "attributes":
      case "notifications":
      case "notification-check":
        return true;
      case "redirect":
        return false;
    }
  });

  // --- Identity switcher state ---
  const authLastUsedFlow = new AuthLastUsedFlow();

  const lastUsedIdentities = $derived(
    Object.values($lastUsedIdentitiesStore.identities).sort(
      (a, b) => b.lastUsedTimestampMillis - a.lastUsedTimestampMillis,
    ),
  );
  const selectedIdentity = $derived($lastUsedIdentitiesStore.selected);

  let identityButtonRef = $state<HTMLElement>();
  let isIdentityPopoverOpen = $state(false);
  let isAuthDialogOpen = $state(false);
  let isAuthenticating = $state(false);
  let isManageIdentitiesDialogOpen = $state(false);
  let authDialogMode = $state<AuthMode>("signin");
  // Authenticates the selected identity (if needed) and hands the session to a
  // new /manage tab — shared with the /mcp flow. Renders its own "You're signed
  // in" confirmation + provider-overlay backdrop via <ManageHandoff> below.
  const manageHandoff = new ManageHandoffFlow();

  const handleSignIn = async (identityNumber: bigint) => {
    try {
      isAuthenticating = true;
      if ($authenticationStore?.identityNumber !== identityNumber) {
        sessionStore.reset();
        // Pass the effective origin so an SSO identity redeems through the gate
        // path. Undefined before the dapp request arrives → plain OpenID path.
        await authLastUsedFlow.authenticate(
          $lastUsedIdentitiesStore.identities[`${identityNumber}`],
          $authorizationStore?.effectiveOrigin,
        );
      }
      lastUsedIdentitiesStore.selectIdentity(identityNumber);
    } finally {
      isIdentityPopoverOpen = false;
      isAuthDialogOpen = false;
      isAuthenticating = false;
    }
  };
  const handleSignUp = async (identityNumber: bigint) => {
    await handleSignIn(identityNumber);
    toaster.success({
      title: $t`You're all set. Your identity has been created.`,
      duration: 4000,
    });
  };
  const handleRemoveIdentity = (identityNumber: bigint) => {
    const isCurrent = selectedIdentity?.identityNumber === identityNumber;
    if (isCurrent) {
      const nextIdentity = lastUsedIdentities.find(
        (identity) => identity.identityNumber !== identityNumber,
      );
      if (nextIdentity !== undefined) {
        lastUsedIdentitiesStore.selectIdentity(nextIdentity.identityNumber);
      }
    }

    // Before the app is authorized, the page's sign-in would act for the
    // identity selected next, so it goes with the removed identity; that one
    // signs in when it's used. Once authorized, the consent screens finish
    // with the sign-in the app was authorized with.
    if (
      $authenticationStore?.identityNumber === identityNumber &&
      $authorizedStore === undefined &&
      isRegularFlow
    ) {
      authenticationStore.reset();
      sessionStore.reset();
    }

    const removedIdentity =
      $lastUsedIdentitiesStore.identities[`${identityNumber}`];
    lastUsedIdentitiesStore.removeIdentity(identityNumber);
    void forgetIdentity(identityNumber);

    isManageIdentitiesDialogOpen = false;
    if (removedIdentity !== undefined) {
      const identityName =
        removedIdentity.name ?? `${removedIdentity.identityNumber}`;
      toaster.create({
        title: $t`Identity removed`,
        description: $t`${identityName} has been removed from this device.`,
        closable: true,
        duration: 5000,
        action: {
          label: $t`Undo`,
          onClick: () => {
            lastUsedIdentitiesStore.restoreIdentity(removedIdentity);
            if (isCurrent) {
              lastUsedIdentitiesStore.selectIdentity(
                removedIdentity.identityNumber,
              );
            }
          },
        },
      });
    }
  };
  const handleManageIdentity = async (): Promise<void> => {
    isIdentityPopoverOpen = false;
    if (selectedIdentity === undefined) return;
    try {
      isAuthenticating = true;
      await manageHandoff.start("/manage", selectedIdentity);
    } catch (error) {
      handleError(error);
    } finally {
      isAuthenticating = false;
    }
  };
  // A held screen takes no identity switch, so one the user was about to make is closed.
  $effect(() => {
    if ($authorizeScreenStore.isHeld) {
      isIdentityPopoverOpen = false;
    }
  });
  const authorizeDefault = async () => {
    const { identityNumber, identity, actor } = $authenticationStore!;
    // The user can switch again while the account is read, also away and back, and what
    // was read is then for a sign-in that has been replaced. Each sign-in has an
    // `identity` of its own.
    const isStale = () => $authenticationStore?.identity !== identity;
    try {
      const origin = $authorizationContextStore.effectiveOrigin;
      const accountNumber = await actor
        .get_default_account(identityNumber, origin)
        .then(throwCanisterError)
        .then((account) => account.account_number[0]);
      if (isStale()) {
        return;
      }
      authorizationStore.authorize(
        Promise.resolve(accountNumber),
        "full-access",
      );
    } catch (error) {
      if (isStale()) {
        return;
      }
      handleError(error);
      authorizationStore.failAuthorization(error);
    }
  };

  // Both of these belong to a request that puts something on screen, and neither can be
  // decided at mount: `prompt: "none"` is known only once the request is parsed. That is
  // what `isReady` reports — a silently answered request never sets the authorization
  // context, so it never turns true. Gating on it skips the credential pre-fetch's one
  // canister query per remembered identity, none of which a silent request uses, and
  // stops counting a page view for a page nobody was shown.
  //
  // The interactive path loses only the gap between mount and request parse, which is
  // over well before the user could act on either.
  let viewCounted = false;
  $effect(() => {
    if (!isReady) {
      return;
    }
    authLastUsedFlow.init(
      lastUsedIdentities.map(({ identityNumber }) => identityNumber),
    );
    if (!viewCounted) {
      viewCounted = true;
      analytics.pageView();
    }
  });
</script>

{#if hasError}
  <ChannelError error={$channelErrorStore!} />
{:else if isReady}
  <div class="flex min-h-[100dvh] flex-col" data-page="new-authorize-view">
    {#if showHeaderFooter}
      <div class="h-[env(safe-area-inset-top)]"></div>
      <Header>
        {#if selectedIdentity !== undefined}
          <button
            bind:this={identityButtonRef}
            class="btn btn-tertiary ms-auto gap-2.5 pe-3 md:-me-3"
            onclick={() => (isIdentityPopoverOpen = true)}
            disabled={$authorizeScreenStore.isHeld}
            aria-label="Switch identity"
          >
            <Avatar size="xs">
              <UserIcon class="size-4" />
            </Avatar>
            <span
              >{selectedIdentity.name ?? selectedIdentity.identityNumber}</span
            >
            <ChevronDownIcon class="size-4" />
          </button>
          {#if isIdentityPopoverOpen}
            <Popover
              anchor={identityButtonRef}
              onClose={() => {
                if (isAuthenticating) {
                  return;
                }
                isIdentityPopoverOpen = false;
              }}
              direction="down"
              align="end"
              distance="0.75rem"
              class="!bg-bg-primary"
            >
              <IdentitySwitcher
                selected={selectedIdentity.identityNumber}
                identities={lastUsedIdentities}
                onSwitchIdentity={async (identityNumber) => {
                  await handleSignIn(identityNumber);
                  await authorizeDefault();
                }}
                onUseAnotherIdentity={() => {
                  isIdentityPopoverOpen = false;
                  isAuthDialogOpen = true;
                }}
                onManageIdentity={handleManageIdentity}
                onManageIdentities={() => {
                  isIdentityPopoverOpen = false;
                  isManageIdentitiesDialogOpen = true;
                }}
                onError={(error) => {
                  isIdentityPopoverOpen = false;
                  handleError(error);
                }}
                onClose={() => (isIdentityPopoverOpen = false)}
              />
            </Popover>
          {/if}
          {#if isAuthDialogOpen}
            <Dialog
              onClose={() => {
                if (isAuthenticating) {
                  return;
                }
                isAuthDialogOpen = false;
                authDialogMode = "signin";
              }}
            >
              <AuthWizard
                onSignIn={async (identityNumber) => {
                  await handleSignIn(identityNumber);
                  await authorizeAddedIdentity(authorizeDefault);
                }}
                onSignUp={async (identityNumber) => {
                  await handleSignUp(identityNumber);
                  await authorizeAddedIdentity(authorizeDefault);
                }}
                onError={(error) => {
                  isAuthDialogOpen = false;
                  isAuthenticating = false;
                  handleError(error);
                }}
                bind:mode={authDialogMode}
                passkeyLabel={authDialogMode === "signin"
                  ? $t`Select a passkey`
                  : undefined}
              >
                <h1
                  class="text-text-primary my-2 self-start text-2xl font-medium"
                >
                  {authDialogMode === "signup"
                    ? $t`Create new identity`
                    : $t`Add existing identity`}
                </h1>
                <p class="text-text-secondary mb-6 self-start text-sm">
                  {$t`Choose method to continue`}
                </p>
              </AuthWizard>
            </Dialog>
          {/if}
        {/if}
      </Header>
    {/if}
    <div class="flex flex-1 flex-col items-center justify-center">
      {@render children()}
    </div>
    {#if showHeaderFooter}
      <Footer />
      <div class="h-[env(safe-area-inset-bottom)]"></div>
    {/if}
  </div>

  {#if isManageIdentitiesDialogOpen}
    <Dialog onClose={() => (isManageIdentitiesDialogOpen = false)}>
      <ManageIdentities
        identities={lastUsedIdentities}
        onRemoveIdentity={handleRemoveIdentity}
      />
    </Dialog>
  {/if}

  <ManageHandoff flow={manageHandoff} />
{/if}
