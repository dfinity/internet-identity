<script lang="ts">
  import Tooltip from "$lib/components/ui/Tooltip.svelte";
  import { formatDate, formatRelative } from "$lib/stores/locale.store";

  type Props = {
    label: string;
    date: Date;
  };

  const { label, date }: Props = $props();
</script>

<div class="flex flex-1 flex-col gap-1">
  <div class="text-text-primary text-xs font-semibold">
    {label}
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
