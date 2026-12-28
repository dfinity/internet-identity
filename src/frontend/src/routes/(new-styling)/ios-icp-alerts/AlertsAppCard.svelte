<script lang="ts">
  import { formatRelative, t } from "$lib/stores/locale.store";
  import { getAppMetadataStore } from "$lib/stores/app-metadata.store";
  import { appUrl, originLabel } from "$lib/utils/urlUtils";
  import AppLogo from "$lib/components/ui/AppLogo.svelte";
  import Toggle from "$lib/components/ui/Toggle.svelte";
  import { NOTIFICATION_APP_NAME } from "./appName";
  import {
    nameOrHostname,
    type AlertsApp,
  } from "$lib/utils/notifications/alertsApps";

  interface Props {
    app: AlertsApp;
    /** Another app in the list goes by the same name, so this one shows its hostname. */
    isNameShared: boolean;
    /** The identity the switch is for, where the list shows several. */
    identityLabel?: string;
    onSwitch: (isMuted: boolean) => Promise<void>;
  }

  const { app, isNameShared, identityLabel, onSwitch }: Props = $props();

  const statusId = $props.id();

  const metadataStore = $derived(getAppMetadataStore(app.origin));
  const hostname = $derived(originLabel(appUrl(app.origin)));
  const name = $derived(nameOrHostname($metadataStore.name, hostname));
  const isOff = $derived(
    app.delivery === "own-app-off" ||
      (app.delivery === "icp-alerts" && app.isMuted),
  );
  const isDuplicate = $derived(app.maybeNotifiesTwice && !app.isMuted);

  const switchLabel = $derived(
    [name, isNameShared ? hostname : undefined, identityLabel]
      .filter((part) => part !== undefined)
      .join(", "),
  );

  let isSwitching = $state(false);

  const handleSwitch = async () => {
    isSwitching = true;
    try {
      await onSwitch(!app.isMuted);
    } finally {
      isSwitching = false;
    }
  };
</script>

<div
  class="bg-bg-secondary ring-border-secondary sm:bg-bg-primary flex min-h-18 items-center gap-3 rounded-3xl py-3.5 ps-3.5 pe-4 tracking-[-0.015em] ring ring-inset"
>
  <span
    class={["transition-[filter,opacity]", isOff && "opacity-45 grayscale"]}
  >
    <AppLogo logo={$metadataStore.logo} size="card" />
  </span>
  <span class="flex min-w-0 flex-1 flex-col gap-px">
    <span
      class={[
        "truncate text-base/5.25 font-semibold transition-colors",
        isOff ? "text-text-tertiary" : "text-text-primary",
      ]}
    >
      {name}
    </span>
    {#if isNameShared}
      <span class="text-text-tertiary truncate text-sm/4.75">{hostname}</span>
    {/if}
    <span
      id={statusId}
      class={[
        "text-sm/4.75",
        isDuplicate ? "text-text-primary font-medium" : "text-text-tertiary",
      ]}
    >
      {#if app.delivery === "own-app"}
        {$t`Notifies you from its own app`}
      {:else if app.delivery === "own-app-off"}
        {$t`Turned off in its own app`}
      {:else if app.isMuted}
        {$t`Off in ${NOTIFICATION_APP_NAME}`}
      {:else if app.maybeNotifiesTwice}
        {$t`Its own app may notify you too`}
      {:else if app.lastNotifiedMillis !== undefined}
        {$formatRelative(new Date(app.lastNotifiedMillis), { style: "long" })}
      {:else}
        {$t`No notifications yet`}
      {/if}
    </span>
  </span>
  {#if app.delivery === "icp-alerts"}
    <Toggle
      class="ms-1 shrink-0"
      checked={!app.isMuted}
      disabled={isSwitching}
      onchange={() => void handleSwitch()}
      aria-label={switchLabel}
      aria-describedby={statusId}
    />
  {/if}
</div>
