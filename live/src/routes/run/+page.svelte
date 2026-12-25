<script lang="ts">
  import { goto } from '$app/navigation';
  import { features } from '$lib/features';
  import { previewRun, type RunConfig } from '$lib/preview';
  import { planRun, startRun } from '$lib/api';
  import type { RunPlan, Foreseeable } from '$lib/types';
  import ConcurrencyChart from '$lib/components/ConcurrencyChart.svelte';

  let config = $state<RunConfig>({
    name: '',
    script: '',
    nvu: 1,
    duration: 0,
    rampUp: 0,
  });

  let plan = $state<RunPlan | null>(null);
  let starting = $state(false);
  let error = $state<string | null>(null);

  const preview = $derived(previewRun(config));

  // Re-fetch the server's pre-flight whenever the inputs change, dropping
  // stale responses via the effect teardown.
  $effect(() => {
    const current = { ...config };
    let cancelled = false;
    planRun(current)
      .then((p) => {
        if (!cancelled) plan = p;
      })
      .catch(() => {
        if (!cancelled) plan = null;
      });
    return () => {
      cancelled = true;
    };
  });

  function describe<T>(f: Foreseeable<T>, format: (v: T) => string): string {
    return f.known ? format(f.value) : `unknown — ${f.reason}`;
  }

  async function submit() {
    starting = true;
    error = null;
    try {
      const { id } = await startRun(config);
      await goto(`/runs/${id}`);
    } catch (e) {
      error = e instanceof Error ? e.message : String(e);
    } finally {
      starting = false;
    }
  }
</script>

<h1>New run</h1>

<form class="card">
  <label>
    Name
    <input type="text" bind:value={config.name} placeholder="my-run" />
  </label>

  <label>
    Script path (.hhs)
    <input type="text" bind:value={config.script} placeholder="/scripts/example.hhs" />
  </label>

  <label>
    Virtual users (nvu)
    <input type="number" min="1" bind:value={config.nvu} />
  </label>

  <label>
    Duration (seconds, 0 = single-shot)
    <input type="number" min="0" bind:value={config.duration} />
  </label>

  <label>
    Ramp-up (seconds, 0 = instant)
    <input type="number" min="0" bind:value={config.rampUp} />
  </label>
</form>

{#if plan?.errors?.length}
  <ul class="errors">
    {#each plan.errors as err (err.line + ':' + err.column)}
      <li>line {err.line}, column {err.column}: {err.message}</li>
    {/each}
  </ul>
{/if}

<section class="card">
<h2>What we can foresee</h2>
<dl>
  <dt>In-flight ceiling</dt>
  <dd>{plan?.inFlightCeiling ?? preview.inFlightCeiling}</dd>

  <dt>Wall clock</dt>
  <dd>{plan?.wallClock ?? preview.wallClock}</dd>

  <dt>Total requests</dt>
  <dd>{describe(plan?.totalRequests ?? preview.totalRequests, (v) => `~${v}`)}</dd>

  <dt>Rate limit</dt>
  <dd>{describe(plan?.rateLimit ?? preview.rateLimit, (v) => `${v}/s`)}</dd>
</dl>

<h3>Ramp-up</h3>
<ConcurrencyChart points={preview.rampCurve} />
</section>

<button
  class="button primary"
  type="button"
  disabled={starting || plan?.scriptValid === false}
  onclick={submit}
>
  {starting ? 'Starting…' : 'Run'}
</button>

{#if !features.startRun}
  <p class="note">Run is not implemented yet — the backend has no start-run API.</p>
{/if}

{#if error}
  <p class="error">{error}</p>
{/if}

<style>
  form,
  section {
    max-width: 44rem;
    margin-bottom: 1.25rem;
  }
  form {
    display: grid;
    grid-template-columns: repeat(3, 1fr);
    gap: 1.1rem 1rem;
  }
  label {
    display: flex;
    flex-direction: column;
    justify-content: space-between;
    gap: 0.4rem;
    color: #475569;
    font-size: 0.8rem;
    font-weight: 600;
  }
  label:nth-child(-n + 2) {
    grid-column: 1 / -1;
  }
  input {
    width: 100%;
    padding: 0.6rem 0.75rem;
    border: 1px solid #cbd5e1;
    border-radius: 0.6rem;
    background: white;
    color: #172033;
    font-size: 0.9rem;
    font-weight: 400;
  }
  input::placeholder {
    color: #94a3b8;
  }
  input:focus {
    border-color: var(--accent);
    outline: 3px solid var(--accent-border);
    outline-offset: 0;
  }
  section h2 {
    margin-top: 0;
  }
  h3 {
    margin: 1.5rem 0 0.75rem;
    color: #1e293b;
    font-size: 0.9rem;
  }
  dl {
    display: grid;
    grid-template-columns: max-content 1fr;
    gap: 0.5rem 1.5rem;
    margin: 0;
    font-size: 0.84rem;
  }
  dt {
    color: #64748b;
  }
  dd {
    margin: 0;
  }
  .note {
    color: #64748b;
    font-size: 0.84rem;
  }
  .error,
  .errors {
    color: #b91c1c;
    font-size: 0.84rem;
  }
  .errors {
    max-width: 44rem;
    margin: 0 0 1.25rem;
    padding: 0.75rem 1rem 0.75rem 2rem;
    border: 1px solid #fecaca;
    border-radius: 0.6rem;
    background: #fef2f2;
  }
  @media (max-width: 700px) {
    form {
      grid-template-columns: 1fr;
    }
  }
</style>
