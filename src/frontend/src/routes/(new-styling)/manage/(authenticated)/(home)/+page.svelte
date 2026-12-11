<script lang="ts">
  import type { PageProps } from "./$types";
  import type { Component } from "svelte";
  import { goto } from "$app/navigation";
  import {
    BookAlertIcon,
    BookOpenIcon,
    MailIcon,
    PlusIcon,
  } from "@lucide/svelte";
  import { t } from "$lib/stores/locale.store";
  import { Trans } from "$lib/components/locale";
  import { deriveSmartActions, type SmartActionId } from "./smartActions";
  import { EMAIL_RECOVERY_SETUP } from "$lib/state/featureFlags";

  const { data }: PageProps = $props();

  const name = $derived(
    data.identityInfo.name[0] ?? data.identityNumber.toString(),
  );

  const smartActions = $derived(
    deriveSmartActions(data.identityInfo, {
      emailRecoveryEnabled: $EMAIL_RECOVERY_SETUP,
    }),
  );

  type SmartActionPresentation = {
    label: string;
    icon: Component;
    onclick: () => void;
  };

  // Each smart-action descriptor produced by `deriveSmartActions` is
  // mapped to its concrete button presentation here. Labels are
  // looked up through `$t` so they re-render on locale change; navigation
  // uses `goto` with a SvelteKit page state so target pages can
  // deep-link straight into the relevant wizard via `afterNavigate`.
  const presentations: Record<SmartActionId, SmartActionPresentation> =
    $derived({
      "add-access-method": {
        label: $t`Add access method`,
        icon: PlusIcon,
        onclick: () => goto("/manage/access", { state: { add: true } }),
      },
      "setup-email": {
        label: $t`Set up recovery email`,
        icon: MailIcon,
        onclick: () => goto("/manage/recovery", { state: { email: true } }),
      },
      "update-email": {
        label: $t`Update recovery email`,
        icon: MailIcon,
        onclick: () => goto("/manage/recovery", { state: { email: true } }),
      },
      "setup-phrase": {
        label: $t`Set up recovery phrase`,
        icon: BookOpenIcon,
        onclick: () => goto("/manage/recovery", { state: { activate: true } }),
      },
      "verify-phrase": {
        label: $t`Verify recovery phrase`,
        icon: BookAlertIcon,
        onclick: () => goto("/manage/recovery", { state: { verify: true } }),
      },
      "reset-phrase": {
        label: $t`Reset recovery phrase`,
        icon: BookOpenIcon,
        onclick: () => goto("/manage/recovery", { state: { reset: true } }),
      },
    });
</script>

<!-- Column max-width matches the option-H design. The 0-min on the
     single grid column prevents the action strip's content width
     from dragging the whole page into horizontal scroll on narrow
     viewports. -->
<div class="grid w-full max-w-[40rem] grid-cols-[minmax(0,1fr)]">
  <header class="flex flex-col gap-3">
    <h1 class="text-text-tertiary text-3xl font-medium tracking-tight">
      <Trans>Welcome, <span class="text-text-primary">{name}</span>.</Trans>
    </h1>
  </header>

  <!-- Mobile: pills run all the way to the viewport edge so partly-
       scrolled-off ones aren't clipped by the page's own horizontal
       padding. Inner padding gives the first/last pill breathing
       room when fully visible. -->
  <div
    class="-mx-4 mt-10 [scrollbar-width:none] overflow-x-auto sm:mx-0 [&::-webkit-scrollbar]:hidden"
  >
    <div class="flex gap-2 px-4 sm:px-0">
      {#each smartActions as action (action.id)}
        {@const presentation = presentations[action.id]}
        {@const Icon = presentation.icon}
        <button
          onclick={presentation.onclick}
          class="btn btn-secondary btn-sm shrink-0 rounded-full whitespace-nowrap"
        >
          <Icon class="size-3.5" />
          {presentation.label}
        </button>
      {/each}
    </div>
  </div>
</div>
