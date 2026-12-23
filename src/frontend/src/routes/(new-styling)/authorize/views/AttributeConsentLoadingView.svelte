<script lang="ts">
  import { t } from "$lib/stores/locale.store";
</script>

<div
  class="flex min-w-0 flex-1 flex-col"
  aria-busy="true"
  aria-label={$t`Loading permissions`}
>
  <div class="flex flex-col items-center gap-6 py-5">
    <div class="skeleton size-20 rounded-2xl"></div>
    <div class="skeleton h-6 w-40 rounded-full"></div>
  </div>
  <div class="skeleton mb-2 h-8 w-52"></div>
  <div class="skeleton mb-6 h-5 w-60"></div>
  <div class="mb-4 flex flex-col gap-1">
    <div class="skeleton h-12 w-full rounded-lg"></div>
  </div>
  <div class="skeleton mb-6 h-4 w-16"></div>
  <div class="skeleton h-12 w-full rounded-lg"></div>
</div>
