<script lang="ts">
  import { getMetadataString, openIdLogo, openIdName } from "$lib/utils/openID";
  import {
    ArrowLeftRightIcon,
    EllipsisVerticalIcon,
    Link2OffIcon,
  } from "@lucide/svelte";
  import { nanosToMillis } from "$lib/utils/time";
  import Select from "$lib/components/ui/Select.svelte";
  import SsoIcon from "$lib/components/icons/SsoIcon.svelte";
  import Tooltip from "$lib/components/ui/Tooltip.svelte";
  import type { OpenIdCredential } from "$lib/generated/internet_identity_types";
  import { formatDate, formatRelative, t } from "$lib/stores/locale.store";
  import Badge from "$lib/components/ui/Badge.svelte";

  interface Props {
    openid: OpenIdCredential;
    onUnlink?: () => void;
    onSwitch?: () => void;
    isCurrentAccessMethod?: boolean;
    isLastAccessMethod?: boolean;
    isSignedInWithRecovery?: boolean;
  }

  const {
    openid,
    onUnlink,
    onSwitch,
    isCurrentAccessMethod = false,
    isLastAccessMethod = false,
    isSignedInWithRecovery = false,
  }: Props = $props();

  // `sso_domain` / `sso_name` are populated by the canister at response
  // time via `openid::generic::sso_fields_for(iss, aud)`. Candid `opt
  // text` surfaces on the TS side as `[] | [string]`, hence the `[0]`
  // unwrap.
  const ssoDomain = $derived(openid.sso_domain[0]);
  const ssoName = $derived(openid.sso_name[0]);
  // Authoritative SSO marker — set by the canister for credentials
  // whose `(iss, aud)` resolves to a registered discoverable provider.
  const isSso = $derived(ssoDomain !== undefined);
  const name = $derived(
    openIdName(openid.iss, openid.aud, openid.metadata, ssoName, ssoDomain),
  );
  const email = $derived(getMetadataString(openid.metadata, "email"));
  const logo = $derived(
    openIdLogo(openid.iss, openid.aud, openid.metadata, ssoDomain),
  );
  const displayName = $derived(name ?? $t`SSO`);
  const options = $derived([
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
    ...(onUnlink !== undefined
      ? [
          {
            label: $t`Unlink`,
            icon: Link2OffIcon,
            disabled:
              (isCurrentAccessMethod && !isLastAccessMethod) ||
              (isLastAccessMethod && !isSignedInWithRecovery),
            tooltip:
              isCurrentAccessMethod && !isLastAccessMethod
                ? $t`Switch to another method before unlinking`
                : isLastAccessMethod && !isSignedInWithRecovery
                  ? $t`Add another method or sign in via recovery to unlink`
                  : undefined,
            onClick: onUnlink,
          },
        ]
      : []),
  ]);
</script>

<div class="mb-3 flex h-9 flex-row items-center">
  <div class="text-fg-primary size-6">
    {#if isSso || logo === undefined}
      <!--
        SSO credentials render the generic SSO icon. We also fall back
        to it when `findConfig` returned nothing (direct-provider
        credentials whose issuer doesn't match any `openid_configs`
        entry, e.g. after client_id rotation) so `{@html logo}` never
        stringifies `undefined` into the DOM.
      -->
      <SsoIcon class="size-6" />
    {:else}
      <!-- eslint-disable-next-line svelte/no-at-html-tags -- logo is a trusted SVG string sourced from the backend canister's openid_configs -->
      {@html logo}
    {/if}
  </div>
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
  {$t`${displayName} account`}
</div>
<div class="text-text-tertiary text-sm">
  {email ?? $t`Hidden email`}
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
          label={$t`Currently signed in with this account`}
          direction="up"
          align="start"
        >
          <span>{$t`Right now`}</span>
        </Tooltip>
      {:else if openid.last_usage_timestamp[0] !== undefined}
        {@const date = new Date(nanosToMillis(openid.last_usage_timestamp[0]))}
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
        <Tooltip label={$t`Has not been used yet`} direction="up" align="start">
          <span>{$t`n/a`}</span>
        </Tooltip>
      {/if}
    </div>
  </div>
  {#if openid.created_at[0] !== undefined}
    {@const date = new Date(nanosToMillis(openid.created_at[0]))}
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
  {$t`Sign in with your ${displayName} account from any device.`}
</div>
