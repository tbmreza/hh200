<script lang="ts">
  import type { RunDetail } from '$lib/types';
  import StatusBadge from '$lib/components/StatusBadge.svelte';
  import RequestList from '$lib/components/RequestList.svelte';
  import ConcurrencyChart from '$lib/components/ConcurrencyChart.svelte';
  import { downloadRunDetail } from '$lib/export';
  import { observedConcurrency } from '$lib/ramp';
  import AnswerCard from '$lib/components/AnswerCard.svelte';
  import AskedQuote from '$lib/components/AskedQuote.svelte';

  let { data } = $props<{ data: { detail: RunDetail } }>();
  const run = $derived(data.detail.run);
  const concurrency = $derived(observedConcurrency(data.detail.requests));

  function download() {
    const base = (run.name || 'run').trim().replace(/[^\w.-]+/g, '_') || 'run';
    downloadRunDetail(data.detail, `${base}-${run.id}.html`);
  }
</script>

<header class="page-head">
  <h1>{run.name}</h1>
  <button class="button" type="button" onclick={download}>Download HTML</button>
</header>

{#if data.detail.question}<AskedQuote reading={data.detail.question} />{/if}
{#if data.detail.verdict}
  <AnswerCard answer={data.detail} />
  <h2>The run</h2>
{/if}

<dl class="card">
  <div>
    <dt>Status</dt>
    <dd><StatusBadge status={run.status} /></dd>
  </div>
  <div>
    <dt>Script path</dt>
    <dd>{run.script_path}</dd>
  </div>
  <div>
    <dt>Started at</dt>
    <dd>{new Date(run.started_at * 1000).toLocaleString()}</dd>
  </div>
  <div>
    <dt>Ended at</dt>
    <dd>{run.ended_at ? new Date(run.ended_at * 1000).toLocaleString() : 'N/A'}</dd>
  </div>
  <div>
    <dt>Concurrency</dt>
    <dd>{run.concurrency}</dd>
  </div>
  <div>
    <dt>Rate limit</dt>
    <dd>{run.rate_limit}</dd>
  </div>
  <div>
    <dt>Control socket</dt>
    <dd>{run.control_socket}</dd>
  </div>
</dl>

<h2>Concurrency</h2>
<div class="card">
  <ConcurrencyChart points={concurrency} />
</div>

<h2>Requests</h2>
<RequestList requests={data.detail.requests} />

<a class="back" href="/runs">&larr; Back to runs</a>

<style>
  .page-head {
    display: flex;
    align-items: center;
    justify-content: space-between;
    gap: 1rem;
    margin-bottom: 1.5rem;
  }
  .page-head h1 {
    margin: 0;
    overflow-wrap: anywhere;
  }
  .page-head button {
    flex: none;
  }
  dl {
    display: grid;
    grid-template-columns: repeat(auto-fit, minmax(13rem, 1fr));
    gap: 1.1rem 1.5rem;
    margin: 0;
  }
  dt {
    margin-bottom: 0.3rem;
    color: #64748b;
    font-size: 0.75rem;
  }
  dd {
    margin: 0;
    font-size: 0.88rem;
    overflow-wrap: anywhere;
  }
  h2 {
    margin: 2rem 0 0.75rem;
  }
  .back {
    display: inline-block;
    margin-top: 1.5rem;
    color: var(--accent-text);
    font-size: 0.84rem;
    font-weight: 700;
    text-decoration: none;
  }
</style>
