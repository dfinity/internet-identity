<script lang="ts">
  import {
    ArrowLeftRightIcon,
    EllipsisVerticalIcon,
    PencilIcon,
    Trash2Icon,
  } from "@lucide/svelte";
  import { nanosToMillis } from "$lib/utils/time";
  import Select from "$lib/components/ui/Select.svelte";
  import Tooltip from "$lib/components/ui/Tooltip.svelte";
  import type { AuthnMethodData } from "$lib/generated/internet_identity_types";
  import { formatDate, formatRelative, t } from "$lib/stores/locale.store";
  import PasskeyIcon from "$lib/components/icons/PasskeyIcon.svelte";
  import { aaguidToString, getAuthnMethodAlias } from "$lib/utils/webAuthn";
  import { onMount } from "svelte";
  import type { Provider } from "$lib/assets/aaguid";
  import Badge from "$lib/components/ui/Badge.svelte";
  import { Trans } from "$lib/components/locale";
  import { isLegacyPasskey } from "../utils";

  interface Props {
    passkey: AuthnMethodData;
    recoveryPhraseStatus: "missing" | "unverified" | "verified";
    onRename?: () => void;
    onRemove?: () => void;
    onSwitch?: () => void;
    recoveryHref: string;
    isCurrentAccessMethod?: boolean;
    isLastAccessMethod?: boolean;
    isSignedInWithRecovery?: boolean;
  }

  const {
    passkey,
    recoveryPhraseStatus,
    onRename,
    onRemove,
    onSwitch,
    recoveryHref,
    isCurrentAccessMethod = false,
    isLastAccessMethod = false,
    isSignedInWithRecovery = false,
  }: Props = $props();

  let knownProviders = $state<Record<string, Provider>>({});

  const alias = $derived.by(() => {
    const value = getAuthnMethodAlias(passkey);
    if (value.length === 0) {
      return;
    }
    return value;
  });
  const aaguid = $derived.by(() => {
    if (!("WebAuthn" in passkey.authn_method)) {
      return;
    }
    const [value] = passkey.authn_method.WebAuthn.aaguid;
    if (value === undefined) {
      return;
    }
    return aaguidToString(new Uint8Array(value));
  });
  const provider = $derived(
    knownProviders !== undefined && aaguid !== undefined
      ? knownProviders[aaguid]
      : undefined,
  );
  const isLegacy = $derived(isLegacyPasskey(passkey));

  const options = $derived([
    ...(onRename !== undefined
      ? [
          {
            label: $t`Rename`,
            icon: PencilIcon,
            onClick: onRename,
          },
        ]
      : []),
    ...(onSwitch !== undefined
      ? [
          {
            label: $t`Switch`,
            icon: ArrowLeftRightIcon,
            disabled: isCurrentAccessMethod,
            tooltip: isCurrentAccessMethod ? $t`Already signed-in` : undefined,
            onClick: onSwitch,
          },
        ]
      : []),
    ...(onRemove !== undefined
      ? [
          {
            label: $t`Remove`,
            icon: Trash2Icon,
            disabled:
              (isCurrentAccessMethod && !isLastAccessMethod) ||
              (isLastAccessMethod && !isSignedInWithRecovery) ||
              (isLegacy && recoveryPhraseStatus !== "verified"),
            tooltip:
              isCurrentAccessMethod && !isLastAccessMethod
                ? $t`Switch to another method before removing`
                : isLastAccessMethod && !isSignedInWithRecovery
                  ? $t`Add another method or sign in via recovery to remove`
                  : isLegacy && recoveryPhraseStatus !== "verified"
                    ? recoveryPhraseStatus === "unverified"
                      ? $t`Verify recovery to remove`
                      : $t`Activate recovery to remove`
                    : undefined,
            onClick: onRemove,
          },
        ]
      : []),
  ]);
  onMount(() => {
    // Lazy load known providers data
    void import("$lib/assets/aaguid").then(
      (data) => (knownProviders = data.default),
    );
  });
</script>

<div>
  <div class="mb-3 flex h-9 flex-row items-center">
    <PasskeyIcon class="text-fg-primary size-6" />
    {#if isCurrentAccessMethod}
      <Tooltip
        label={$t`Currently active`}
        description={$t`This is the access method you're currently signed in with.`}
        direction="up"
      >
        <Badge
          color="success"
          size="sm"
          dot
          class="ms-2 flex-none cursor-default select-none"
          tabindex={0}>{$t`Active`}</Badge
        >
      </Tooltip>
    {/if}
    {#if isLegacy}
      <div
        class={[
          "ms-2 rounded-full border px-2 py-0.5 text-xs font-medium",
          "border-[#d3d8e6] bg-[#e8e9f2] text-[#4e566c]",
          "dark:border-[#34384b] dark:bg-[#1f212d] dark:text-[#9ba2c6]",
        ]}
      >
        {$t`Legacy`}
      </div>
    {/if}
    {#if options.length > 0}
      <Select {options} align="end">
        <button
          class="btn btn-tertiary btn-sm btn-icon ms-auto"
          aria-label={$t`More options`}
        >
          <EllipsisVerticalIcon class="size-5" />
        </button>
      </Select>
    {/if}
  </div>
  <div class="text-text-primary mb-1 text-base font-semibold">
    {#if alias === undefined}
      {#if provider === undefined}
        {$t`Unknown`}
      {:else}
        {provider.name}
      {/if}
    {:else}
      {alias}
    {/if}
  </div>
  <div class="text-text-tertiary text-sm">
    {#if alias === undefined || provider === undefined}
      {$t`Passkey`}
    {:else}
      {$t`Passkey (${provider.name})`}
    {/if}
  </div>
  <div class="border-border-tertiary my-5 border-t"></div>
  <div class="mb-4 flex flex-row">
    <div class="flex flex-1 flex-col gap-1">
      <div class="text-text-primary text-xs font-semibold">
        {$t`Last used`}
      </div>
      <div class="text-text-primary cursor-default text-xs">
        {#if isCurrentAccessMethod}
          <Tooltip
            label={$t`Currently signed in with this passkey`}
            direction="up"
            align="start"
          >
            <span>{$t`Right now`}</span>
          </Tooltip>
        {:else if passkey.last_authentication[0] !== undefined}
          {@const date = new Date(
            nanosToMillis(passkey.last_authentication[0]),
          )}
          <Tooltip
            label={$formatDate(date, {
              timeStyle: "short",
              dateStyle: "medium",
            })}
            direction="up"
            align="start"
          >
            <span>{$formatRelative(date, { style: "long" })}</span>
          </Tooltip>
        {:else}
          <Tooltip
            label={$t`Has not been used yet`}
            direction="up"
            align="start"
          >
            <span>{$t`n/a`}</span>
          </Tooltip>
        {/if}
      </div>
    </div>
    {#if passkey.created_at[0] !== undefined}
      {@const date = new Date(nanosToMillis(passkey.created_at[0]))}
      <div class="flex flex-1 flex-col gap-1">
        <div class="text-text-primary text-xs font-semibold">
          {$t`Added`}
        </div>
        <div class="text-text-primary cursor-default text-xs">
          <Tooltip
            label={$formatDate(date, {
              timeStyle: "short",
              dateStyle: "medium",
            })}
            direction="up"
            align="start"
          >
            <span>{$formatRelative(date, { style: "long" })}</span>
          </Tooltip>
        </div>
      </div>
    {/if}
  </div>
  <div class="text-text-primary text-xs">
    {#if isLegacy}
      <Trans>
        Created on the old Internet Identity site. Can only be used to
        <a
          href={recoveryHref}
          target="_blank"
          rel="noopener"
          class="text-text-primary font-semibold outline-0 hover:underline focus-visible:underline"
          >recover</a
        >, when upgrading from an identity number.
      </Trans>
    {:else if provider?.type === "cloud"}
      {provider.platform === undefined
        ? $t`Stored in your ${provider.account} account and synced across your devices.`
        : $t`Stored in your ${provider.account} account and synced across your ${provider.platform} devices.`}
    {:else if provider?.type === "os"}
      {$t`Stored and usable only on the ${provider.platform} device it was created on.`}
    {:else if provider?.type === "device"}
      {$t`Kept on a physical key. Authenticate on supported devices via tap/insert.`}
    {:else if provider?.type === "browser"}
      {provider.platform === undefined
        ? $t`Stored and usable only in ${provider.browser} on the device it was created on.`
        : $t`Stored and usable only in ${provider.browser} on the ${provider.platform} device it was created on.`}
    {:else}
      {$t`Stored securely on your device, in your password manager, or on a security key.`}
    {/if}
  </div>
</div>
