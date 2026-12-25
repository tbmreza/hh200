<script lang="ts">
  import NotImplemented from '$lib/components/NotImplemented.svelte';

  let { data } = $props<{ data: { implemented: boolean } }>();
</script>

<div class="page-heading">
  <div>
    <p class="eyebrow">Real-time observability</p>
    <h1>Live monitor</h1>
    <p class="lede">Keep an eye on active traffic, throughput, and worker health from one place.</p>
  </div>
</div>

{#if data.implemented}
  <!-- future: live run + control bar -->
{:else}
  <NotImplemented feature="Live run data" endpoint="GET /api/runs/live" />
{/if}

<style>
  .page-heading {
    margin-bottom: 2rem;
  }
  h1 {
    margin: 0;
  }
  .eyebrow {
    margin: 0 0 0.55rem;
    color: var(--accent-text);
    font-size: 0.68rem;
    font-weight: 800;
    letter-spacing: 0.13em;
    text-transform: uppercase;
  }
  .lede {
    max-width: 35rem;
    margin: 0.75rem 0 0;
    color: #64748b;
    font-size: 0.95rem;
    line-height: 1.6;
  }
</style>
