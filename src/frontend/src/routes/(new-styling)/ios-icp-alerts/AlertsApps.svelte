<script lang="ts">
  import SmartphoneIcon from "@lucide/svelte/icons/smartphone";
  import UserIcon from "@lucide/svelte/icons/user";
  import { formatRelative, t } from "$lib/stores/locale.store";
  import { Trans } from "$lib/components/locale";
  import Avatar from "$lib/components/ui/Avatar.svelte";
  import { appUrl, originLabel } from "$lib/utils/urlUtils";
  import AlertsAppCard from "./AlertsAppCard.svelte";
  import GhostNotifications from "./GhostNotifications.svelte";
  import { NOTIFICATION_APP_NAME } from "./appName";
  import { derived } from "svelte/store";
  import { getAppMetadataStore } from "$lib/stores/app-metadata.store";
  import {
    nameOrHostname,
    originsSharingAName,
    type AlertsIdentity,
  } from "$lib/utils/notifications/alertsApps";

  interface Props {
    identities: AlertsIdentity[];
    onSwitch: (
      identityNumber: bigint,
      origin: string,
      isMuted: boolean,
    ) => Promise<void>;
  }

  const { identities, onSwitch }: Props = $props();

  const hasPossibleDuplicate = $derived(
    identities.some(({ apps }) =>
      apps.some(({ maybeNotifiesTwice, isMuted }) => {
        return maybeNotifiesTwice && !isMuted;
      }),
    ),
  );

  const origins = $derived([
    ...new Set(
      identities.flatMap(({ apps }) => apps.map(({ origin }) => origin)),
    ),
  ]);
  const sharedNameOrigins = $derived(
    derived(
      origins.map((origin) => getAppMetadataStore(origin)),
      (metadata) =>
        originsSharingAName(
          origins.map((origin, index) => ({
            origin,
            name: nameOrHostname(
              metadata[index].name,
              originLabel(appUrl(origin)),
            ),
          })),
        ),
    ),
  );

  const createdLabel = ({
    createdAtMillis,
  }: AlertsIdentity): string | undefined =>
    createdAtMillis !== undefined
      ? $t`Created ${$formatRelative(new Date(createdAtMillis), { style: "long" })}`
      : undefined;

  /** What tells `identity` apart from the others with its name: when it was created, or
   *  its number where that reads the same for two of them. */
  const distinctionOf = (identity: AlertsIdentity): string | undefined => {
    const namesakes = identities.filter(({ name }) => name === identity.name);
    if (identity.name === undefined || namesakes.length === 1) {
      return undefined;
    }
    const labels = namesakes.map(createdLabel);
    const isDistinct =
      new Set(labels).size === labels.length && !labels.includes(undefined);
    return isDistinct
      ? createdLabel(identity)
      : identity.identityNumber.toString();
  };

  const heading =
    "text-text-primary text-[1.75rem]/8.5 font-medium tracking-[-0.02em] text-balance";
  const body = "text-text-tertiary mt-3 px-3 text-base text-balance";
</script>

{#if identities.length === 0}
  <div
    class="flex min-w-0 flex-1 flex-col items-center justify-center gap-11 pb-16"
  >
    <div class="relative h-99 w-82.5">
      <GhostNotifications />
    </div>
    <div class="px-5 text-center">
      <h1 class={heading}>{$t`No apps yet`}</h1>
      <p class={body}>
        <!-- prettier-ignore -->
        <Trans>
          Apps you allow to notify you will show up here.
        </Trans>
      </p>
    </div>
  </div>
{:else}
  <div class="flex min-w-0 flex-1 flex-col items-stretch pt-7">
    <div class="px-5 text-center">
      <h1 class={heading}>{$t`Your apps`}</h1>
      <p class={body}>
        {#if hasPossibleDuplicate}
          <!-- prettier-ignore -->
          <Trans>
            Getting a notification twice? Turn that app off here.
          </Trans>
        {:else}
          <Trans>
            Choose which ones notify you through {NOTIFICATION_APP_NAME}.
          </Trans>
        {/if}
      </p>
    </div>
    <div class="mt-8 flex flex-col gap-7">
      {#each identities as identity (identity.identityNumber)}
        {@const identityName =
          identity.name ?? identity.identityNumber.toString()}
        {@const distinction = distinctionOf(identity)}
        {@const identityLabel =
          distinction === undefined
            ? identityName
            : `${identityName}, ${distinction}`}
        <section aria-label={identityLabel}>
          {#if identities.length > 1}
            <h2
              class="text-text-primary mb-3 flex items-center gap-2.5 px-1.5 text-[0.9375rem]/5 font-semibold"
            >
              <Avatar size="xs" aria-hidden="true">
                <UserIcon class="size-3.5" />
              </Avatar>
              <span class="min-w-0 truncate">{identityName}</span>
              {#if distinction !== undefined}
                <span class="text-text-tertiary shrink-0 text-sm font-normal">
                  {distinction}
                </span>
              {/if}
            </h2>
          {/if}
          <ul class="flex flex-col gap-3">
            {#each identity.apps as app (app.origin)}
              <li>
                <AlertsAppCard
                  {app}
                  isNameShared={$sharedNameOrigins.has(app.origin)}
                  identityLabel={identities.length > 1
                    ? identityLabel
                    : undefined}
                  onSwitch={(isMuted) =>
                    onSwitch(identity.identityNumber, app.origin, isMuted)}
                />
              </li>
            {/each}
          </ul>
        </section>
      {/each}
    </div>
    <p class="text-text-tertiary mt-auto pt-6 text-center text-sm">
      <SmartphoneIcon
        class="me-1 inline size-4 align-[-0.1875rem]"
        aria-hidden="true"
      />
      <!-- prettier-ignore -->
      <Trans>
        Changes apply to this device only.
      </Trans>
    </p>
  </div>
{/if}
