<script lang="ts">
	import type { QuestionsResponse } from '$lib/types';
	import { askedText, inWords, questionHref, summarize } from '$lib/questions';

	let { data }: { data: QuestionsResponse } = $props();

	const load = (q: QuestionsResponse['questions'][number]) =>
		q.lines.filter((l) => l.name === 'users' || l.name === 'within').map(inWords).join(' ');
</script>

<h1>Questions</h1>
<p class="intro">One row for each <code>.hhs.md</code> file in <code>{data.root}</code>, with the answer its latest run gave.</p>

{#if !data.complete}
	<p class="note" role="status">
		There are too many folders here to search them all. Start <code>hh200 browse</code> closer to your documents,
		or set <code>HH200_SCRIPT_ROOT</code>.
	</p>
{/if}

{#if data.questions.length === 0}
	<section class="card">
		<h2>No questions yet</h2>
		<p>
			A question is a Markdown file ending in <code>.hhs.md</code>: the words of whoever asked, and the script that
			tests them.
		</p>
		<pre>{`# Can checkout take payday?

> It has to [work](#failed,p95) for [1,200 users](#users) [at the same time](#within).

\`\`\`hhs
[Load]
users: 1200
within: 10s

[Specs]
p95 <= 1s

POST http://localhost:8080/orders
{ "item": "mug" }
\`\`\``}</pre>
	</section>
{:else}
	<div class="table-wrap">
		<table>
			<thead><tr><th>What was asked</th><th>What we test</th><th>Latest answer</th><th>Runs</th></tr></thead>
			<tbody>
				{#each data.questions as q (q.path)}
					{@const latest = q.runs[0]}
					{@const summary = latest && summarize(latest)}
					<tr>
						<td>
							<a href={questionHref(q.path)}>{q.title}</a>
							<small>{askedText(q) || q.path}</small>
						</td>
						<td>{q.error ? 'Can’t be read: open it to see why' : load(q) || 'Runs once'}</td>
						<td>
							{#if latest && summary}
								<span class="answer {summary.tone}">{summary.headline}</span>
								<small>
									{new Date(latest.run.started_at * 1000).toLocaleString()}{latest.sameScript ? '' : ', before the document changed'}
								</small>
							{:else}
								<span class="answer">Not run yet</span>
							{/if}
						</td>
						<td>{q.runCount}</td>
					</tr>
				{/each}
			</tbody>
		</table>
	</div>
{/if}

<style>
	h1 {
		margin-bottom: 0.5rem;
	}
	.intro {
		margin: 0 0 1.5rem;
		color: #64748b;
		font-size: 0.9rem;
		overflow-wrap: anywhere;
	}
	.note {
		padding: 0.75rem 1rem;
		border-radius: 0.75rem;
		background: #fff7e6;
		color: #92400e;
		font-size: 0.88rem;
	}
	.table-wrap {
		overflow-x: auto;
		border: 1px solid #e6eaf1;
		border-radius: 1rem;
		background: white;
	}
	table {
		width: 100%;
		min-width: 640px;
		border-collapse: collapse;
		font-size: 0.9rem;
	}
	th {
		color: #64748b;
		font-size: 0.78rem;
		font-weight: 600;
	}
	th,
	td {
		padding: 0.9rem 1.15rem;
		border-bottom: 1px solid #eef1f5;
		text-align: left;
		vertical-align: top;
	}
	tbody tr:last-child td {
		border-bottom: 0;
	}
	a {
		color: var(--accent-text);
		font-weight: 700;
	}
	small {
		display: block;
		margin-top: 0.25rem;
		color: #64748b;
	}
	.answer {
		font-weight: 700;
		color: #475569;
	}
	.answer.yes {
		color: #047857;
	}
	.answer.maybe,
	.answer.running {
		color: #92400e;
	}
	.answer.no {
		color: #b91c1c;
	}
	pre {
		overflow-x: auto;
		padding: 1rem;
		border-radius: 0.6rem;
		background: #111827;
		color: #dbe2ec;
		font-size: 0.82rem;
	}
</style>
