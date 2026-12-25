<script lang="ts">
  interface Props {
    /** Leaves the middle row's place open, for a card drawn in front of it. */
    hasOpenMiddle?: boolean;
  }

  const { hasOpenMiddle = false }: Props = $props();

  const ghostRow =
    "flex h-15.5 items-center gap-3 rounded-3xl bg-fg-primary/6 ps-3 pe-3.5 ring ring-fg-primary/6 ring-inset";
  const ghostTile = "size-9 rounded-[0.5625rem] bg-fg-primary/6";
  const ghostBar = "h-2 rounded-sm bg-fg-primary/6";
  /** The third of the five rows, counted from 0. */
  const MIDDLE_ROW = 2;
</script>

<!-- Furniture, faded out towards the edges so it reads as notifications in general
     rather than as a list of five. -->
<div
  aria-hidden="true"
  class="absolute -inset-5 [mask-image:radial-gradient(circle_at_50%_50%,#000_30%,transparent_72%)] p-5"
>
  <div class="flex h-full flex-col justify-center gap-3">
    {#each [0, 1, 2, 3, 4] as row (row)}
      {#if hasOpenMiddle && row === MIDDLE_ROW}
        <div class="h-15.5"></div>
      {:else}
        <div class={ghostRow}>
          <span class={ghostTile}></span>
          <span class="flex flex-col gap-2">
            <span class={[ghostBar, "w-30"]}></span>
            <span class={[ghostBar, "w-45"]}></span>
          </span>
        </div>
      {/if}
    {/each}
  </div>
</div>
