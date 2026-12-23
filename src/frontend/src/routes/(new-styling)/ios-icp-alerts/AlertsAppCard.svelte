<script lang="ts">
  import { formatRelative, t } from "$lib/stores/locale.store";
  import { getAppMetadataStore } from "$lib/stores/app-metadata.store";
  import { appUrl, originLabel } from "$lib/utils/urlUtils";
  import AppLogo from "$lib/components/ui/AppLogo.svelte";
  import Toggle from "$lib/components/ui/Toggle.svelte";
  import { NOTIFICATION_APP_NAME } from "./appName";
  import type { AlertsApp } from "$lib/utils/notifications/alertsApps";

  interface Props {
    app: AlertsApp;
    onSwitch: (isMuted: boolean) => Promise<void>;
  }

  const { app, onSwitch }: Props = $props();

  const metadataStore = $derived(getAppMetadataStore(app.origin));
  const name = $derived($metadataStore.name ?? originLabel(appUrl(app.origin)));
  const isOff = $derived(app.isMuted || app.delivery === "own-app-off");
  const isDuplicate = $derived(app.maybeNotifiesTwice && !app.isMuted);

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
        "truncate text-base/[21px] font-semibold transition-colors",
        isOff ? "text-text-tertiary" : "text-text-primary",
      ]}
    >
      {name}
    </span>
    <span
      class={[
        "text-sm/[19px]",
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
        {$t`Its own app notifies you too`}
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
      aria-label={name}
    />
  {/if}
</div>
