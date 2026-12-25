<script lang="ts">
	import { getQuestion, sendSignal, setAgreed, startRun } from '$lib/api';
	import AnswerCard from '$lib/components/AnswerCard.svelte';
	import AskedQuote from '$lib/components/AskedQuote.svelte';
	import LineDetails from '$lib/components/LineDetails.svelte';
	import { inWords, linesFor, loadLines, overdue, parseSeconds, phraseTag, readiness, summarize, trying } from '$lib/questions';
	import type { AskedPart, Line, QuestionDetail } from '$lib/types';

	let { data }: { data: { path: string; question: QuestionDetail } } = $props();

	// The page's own reads, newer than what it was opened with.
	let fresh = $state<QuestionDetail | null>(null);
	const file = $derived(fresh?.path === data.question.path ? fresh : data.question);

	// Another `within` to try. Only ticking writes it to the file.
	let typed = $state<string | null>(null);
	const tried = $derived(typed === null ? null : parseSeconds(typed));
	const q = $derived({ ...file, ...trying(file, tried) });
	const fileLines = $derived(loadLines(file.source));
	const latest = $derived(q.runs[0]);
	const running = $derived(latest?.run.status === 'running' && !overdue(latest, Date.now()));
	const finished = $derived(q.runs.find((r) => r.run.status !== 'running'));

	// What the details are about, by place, so that it survives a reload.
	let chosen = $state<{ quote: number; part: number } | { line: string } | null>(null);
	const phrases = $derived(q.asked.flatMap((parts) => parts.filter((p) => p.about)));
	const unlinked = $derived(q.lines.filter((l) => !l.linked && l.difference !== 'same'));
	const selectedLine = $derived(chosen && 'line' in chosen ? q.lines.find((l) => l.name === (chosen as { line: string }).line) : undefined);
	const selectedPart = $derived.by((): AskedPart | null => {
		if (selectedLine) return null;
		const kept = chosen && 'quote' in chosen ? q.asked[chosen.quote]?.[chosen.part] : undefined;
		if (kept?.about) return kept;
		return phrases.find((p) => ['easier', 'added'].includes(phraseTag(p, q.lines).tone)) ?? phrases[0] ?? null;
	});

	function select(part: AskedPart) {
		const quote = q.asked.findIndex((parts) => parts.includes(part));
		if (quote >= 0) chosen = { quote, part: q.asked[quote]!.indexOf(part) };
	}

	// Hovering counts after a moment, so that the pointer can cross a phrase on
	// its way to the checkbox without changing what the checkbox is about.
	let hovering: ReturnType<typeof setTimeout> | undefined;
	function hover(show: (() => void) | null) {
		clearTimeout(hovering);
		if (show) hovering = setTimeout(show, 150);
	}

	// Goes up with each action, so that a read that began before one is dropped.
	let turn = 0;
	let busy = $state(false);
	let failure = $state<string | null>(null);

	async function act(action: () => Promise<unknown>) {
		if (busy) return;
		busy = true;
		failure = null;
		turn++;
		try {
			await action();
		} catch (e) {
			failure = e instanceof Error ? e.message : String(e);
		}
		try {
			fresh = await getQuestion(data.path);
		} catch {
			lost = true;
		} finally {
			turn++;
			busy = false;
		}
	}

	const agree = (line: Line, agreed: boolean) =>
		act(async () => {
			const kept = file.lines.find((l) => l.name === line.name)?.text ?? line.text;
			const within = line.text === kept ? undefined : `${tried}s`;
			await setAgreed({ path: file.path, source: file.source, line: kept, agreed, within });
			if (line.name === 'within') typed = null;
		});
	const run = () => act(() => startRun({ name: '', script: q.path, nvu: 1, duration: 0, rampUp: 0 }));

	// Follow the run, and the file as it is saved in an editor.
	let lost = $state(false);
	$effect(() => {
		const wait = running ? 1000 : 3000;
		let timer: ReturnType<typeof setTimeout>;
		let stopped = false;
		const tick = async () => {
			if (document.visibilityState === 'visible') {
				try {
					const began = turn;
					const read = await getQuestion(data.path);
					if (began === turn && !busy) fresh = read;
					lost = false;
				} catch {
					lost = true;
				}
			}
			if (!stopped) timer = setTimeout(tick, wait);
		};
		timer = setTimeout(tick, wait);
		return () => {
			stopped = true;
			clearTimeout(timer);
		};
	});
</script>

<svelte:head><title>{q.title}</title></svelte:head>

<a class="up" href="/">Questions</a>
<header>
	<div>
		<h1>{q.title}</h1>
		<p class="path">{q.path}</p>
	</div>
	{#if running}
		<button class="button" type="button" disabled={busy} onclick={() => act(() => sendSignal('stop'))}>Stop the run</button>
	{:else}
		<button class="button primary" type="button" disabled={busy || q.error !== null} onclick={run}>
			{q.runs.length > 0 ? 'Run again' : 'Run it'}
		</button>
	{/if}
</header>

{#if failure}<p class="failure" role="alert">{failure}</p>{/if}
{#if lost}<p class="failure" role="alert">hh200 doesn’t answer, so this page may be out of date.</p>{/if}

{#if q.error}
	<pre class="failure" role="alert">{q.error}</pre>
{:else}
	{#if q.asked.length > 0}
		<AskedQuote reading={q} selected={selectedPart} onselect={select} onhover={(part) => hover(part && (() => select(part)))} />
	{:else if q.lines.length > 0}
		<p class="path">
			Nobody’s words are linked to this test yet. Quote them, and link each phrase to a line:
			<code>&gt; [at the same time](#within)</code>
		</p>
	{/if}

	<p class="ready">{readiness(q)}</p>

	{#if unlinked.length > 0}
		<p class="extra">
			{q.asked.length > 0 ? 'Not in the question:' : 'Our test:'}
			{#each unlinked as line (line.text)}
				<button
					type="button"
					class:agreed={line.agreement?.covers}
					aria-pressed={selectedLine === line}
					onmouseenter={() => hover(() => (chosen = { line: line.name }))}
					onmouseleave={() => hover(null)}
					onfocus={() => (chosen = { line: line.name })}
					onclick={() => (chosen = { line: line.name })}>{inWords(line)}</button
				>
			{/each}
		</p>
	{/if}

	{#if selectedLine || selectedPart}
		<section class="card details">
			<LineDetails
				{busy}
				fileWithin={(file.withinMs ?? 0) / 1000}
				bind:typed
				onagree={agree}
				words={selectedPart?.text ?? null}
				lines={selectedLine ? [selectedLine] : selectedPart ? linesFor(selectedPart, q.lines) : []}
			/>
		</section>
	{/if}
{/if}

{#if fileLines.length > 0}
	<section class="file" aria-label="The file's load lines">
		<h2>In {q.path} now</h2>
		{#each fileLines as line, i (i)}
			<div class:agreed={/^\s*agreed:/.test(line)} class:heading={/^\s*\[/.test(line)}>{line}</div>
		{/each}
	</section>
{/if}

{#if latest?.run.status === 'running'}
	<section class="card running" role="status">
		{#if running}
			<strong>Running</strong>
			{latest.requestCount.toLocaleString('en')} requests so far
		{:else}
			<strong>A run started at {new Date(latest.run.started_at * 1000).toLocaleString()} never finished.</strong>
			It was probably killed.
		{/if}
	</section>
{/if}

{#if finished}
	<h2>Latest answer</h2>
	{#if !finished.sameScript}
		<p class="path">The document has changed since this run, so the answer is about how it was then. An agreement counts from the next run.</p>
	{/if}
	<AnswerCard answer={finished} />

	<h2>Runs of this question</h2>
	<div class="card runs">
		<table>
			<thead><tr><th>Run</th><th>Answer</th></tr></thead>
			<tbody>
				{#each q.runs as r (r.run.id)}
					<tr>
						<td><a href="/runs/{r.run.id}">{new Date(r.run.started_at * 1000).toLocaleString()}</a></td>
						<td>{summarize(r).headline}</td>
					</tr>
				{/each}
			</tbody>
		</table>
		{#if q.runCount > q.runs.length}<p class="path">The latest {q.runs.length} of {q.runCount}.</p>{/if}
	</div>
{/if}

<style>
	.up {
		color: var(--accent-text);
		font-size: 0.88rem;
		font-weight: 700;
		text-decoration: none;
	}
	header {
		display: flex;
		align-items: center;
		justify-content: space-between;
		gap: 1rem;
		margin: 0.4rem 0 1.5rem;
	}
	header h1 {
		margin: 0;
		overflow-wrap: anywhere;
	}
	header .button {
		flex: none;
	}
	.path {
		margin: 0.35rem 0 0.75rem;
		color: #64748b;
		font-size: 0.88rem;
		overflow-wrap: anywhere;
	}
	.ready {
		margin: 0 0 1rem;
		font-weight: 600;
	}
	.extra {
		display: flex;
		flex-wrap: wrap;
		gap: 0.5rem;
		align-items: center;
		color: #64748b;
		font-size: 0.88rem;
	}
	.extra button {
		padding: 0.3rem 0.7rem;
		border: 2px solid transparent;
		border-radius: 0.6rem;
		background: #dbe7ff;
		color: #1e40af;
		font-weight: 600;
		cursor: pointer;
	}
	.extra button.agreed {
		background: #d9f5e6;
		color: #065f46;
	}
	.extra button[aria-pressed='true'] {
		border-color: #111827;
	}
	/* Room for one line's details, so the page below mostly stays still on hover. */
	.details {
		min-height: 15.5rem;
	}
	.running {
		margin-top: 1rem;
		background: #fff7e6;
	}
	.failure {
		padding: 0.75rem 1rem;
		border-radius: 0.75rem;
		background: #fef2f2;
		color: #991b1b;
		font-size: 0.88rem;
		overflow-x: auto;
	}
	h2 {
		margin: 2rem 0 0.75rem;
	}
	.runs table {
		width: 100%;
		border-collapse: collapse;
		font-size: 0.88rem;
	}
	.runs th {
		color: #64748b;
		font-size: 0.78rem;
		font-weight: 600;
	}
	.runs th,
	.runs td {
		padding: 0.5rem 1rem 0.5rem 0;
		text-align: left;
	}
	.runs a {
		color: var(--accent-text);
		font-weight: 600;
	}
	.file {
		margin-top: 1.25rem;
		padding: 1rem 0 1.15rem;
		border-radius: 1rem;
		background: #111827;
		color: #dbe2ec;
		font: 0.9rem/1.6 ui-monospace, 'JetBrains Mono', Menlo, monospace;
	}
	.file h2 {
		margin: 0;
		padding: 0 1.25rem 0.5rem;
		color: white;
		font: 600 0.95rem system-ui, sans-serif;
	}
	.file div {
		min-height: 1.6em;
		padding: 0 1.25rem;
		overflow-wrap: anywhere;
		white-space: pre-wrap;
	}
	.file .heading {
		color: #9fb0c9;
	}
	.file .agreed {
		background: #3b2a1e;
		color: #ffd9c7;
	}
</style>
