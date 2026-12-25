<script lang="ts">
	import type { Answer } from '$lib/types';
	import { downloadAnswer } from '$lib/export';
	import { notShown, summarize } from '$lib/questions';
	import StartsChart from './StartsChart.svelte';

	let { answer }: { answer: Answer } = $props();

	const summary = $derived(summarize(answer));
	const untested = $derived(notShown(answer));
	const late = $derived(answer.verdict ? `Latest ${Math.ceil(answer.verdict.latestMs).toLocaleString('en')} ms late` : '');
	const doubtful = $derived(answer.verdict?.outcome === 'inconclusive');
</script>

<section class="card">
	<div class="headline {summary.tone}">
		<h2>{summary.headline}</h2>
		<p>{summary.detail}</p>
	</div>

	{#if answer.verdict}
		<table>
			<thead><tr><th>Check</th><th>What happened</th><th>Result</th></tr></thead>
			<tbody>
				{#each answer.verdict.checks as check (check.line)}
					<tr>
						<td><code>{check.line}</code></td>
						<td>{check.measured}</td>
						<td class:broken={!check.holds}>
							{check.holds ? (doubtful ? 'Holds, but proves nothing' : 'Holds') : 'Broken'}
						</td>
					</tr>
				{/each}
				<tr>
					<td>Users started on time</td>
					<td>{late}</td>
					<td class:broken={answer.verdict.latestMs > 100}>
						{answer.verdict.latestMs > 100 ? 'Too late for a fair test' : 'Fair test'}
					</td>
				</tr>
			</tbody>
		</table>
		{#if untested}<p class="untested"><strong>Not shown:</strong> {untested}</p>{/if}
		<StartsChart starts={answer.verdict.starts} />
		{#if answer.question}
			<button class="button" type="button" onclick={() => downloadAnswer(answer)}>
				Download the answer
			</button>
		{/if}
	{/if}
</section>

<style>
	.headline {
		margin: -0.35rem -0.6rem 1rem;
		padding: 1rem 1.15rem;
		border-radius: 0.75rem;
	}
	.headline h2 {
		margin: 0;
		color: inherit;
		font-size: 1.35rem;
	}
	.headline p {
		margin: 0.35rem 0 0;
		color: #334155;
		font-size: 0.9rem;
	}
	.yes {
		background: #e2f8ed;
		color: #065f46;
	}
	.maybe,
	.running {
		background: #fff7e6;
		color: #92400e;
	}
	.no {
		background: #fef2f2;
		color: #b91c1c;
	}
	.unknown {
		background: #eef1f6;
		color: #334155;
	}
	table {
		width: 100%;
		margin-bottom: 1rem;
		border-collapse: collapse;
		font-size: 0.88rem;
	}
	th {
		color: #64748b;
		font-size: 0.78rem;
		font-weight: 600;
	}
	th,
	td {
		padding: 0.55rem 0.75rem 0.55rem 0;
		border-bottom: 1px solid #eef1f5;
		text-align: left;
	}
	.broken {
		color: #b91c1c;
		font-weight: 700;
	}
	.untested {
		margin: 0 0 1.25rem;
		font-size: 0.9rem;
	}
	.button {
		margin-top: 1rem;
	}
</style>
