<script lang="ts">
  import { t } from "$lib/stores/locale.store";
  import Logo from "$lib/components/ui/Logo.svelte";
  import GhostNotifications from "./GhostNotifications.svelte";

  const { title, body }: { title: string; body?: string } = $props();
</script>

<div
  aria-hidden="true"
  class="relative flex h-[396px] w-[330px] items-center justify-center"
>
  <GhostNotifications hasOpenMiddle />

  <div
    class="bg-bg-secondary ring-border-secondary relative flex w-[330px] items-center gap-3 rounded-3xl py-[11px] pr-3.5 pl-3 text-left font-sans tracking-[-0.015em] shadow-[0_20px_40px_rgba(0,0,0,.18)] ring ring-inset"
  >
    <span
      class="flex size-9 shrink-0 items-center justify-center rounded-[9px] bg-linear-to-b from-[#2a2a2d] to-[#1a1a1c] text-white shadow-[inset_0_0_0_1px_rgba(255,255,255,.14),inset_0_1px_0_rgba(255,255,255,.12)]"
    >
      <Logo class="block h-[11px] w-[23px]" />
    </span>
    <div class="flex min-w-0 flex-1 flex-col">
      <div class="flex items-baseline justify-between gap-2">
        <span class="text-text-primary truncate text-sm/[19px] font-semibold">
          {title}
        </span>
        <span class="text-text-tertiary shrink-0 text-xs/[19px]">{$t`now`}</span
        >
      </div>
      {#if body !== undefined}
        <span class="text-text-secondary truncate text-sm/[19px]">{body}</span>
      {/if}
    </div>
  </div>
</div>
