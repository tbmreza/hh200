<script lang="ts">
	import type { Verdict } from '$lib/types';

	let { starts }: { starts: Verdict['starts'] } = $props();

	// Drawn at its real width, so that labels keep their size on a phone.
	let W = $state(640);
	const H = 190;
	const PAD = { top: 12, right: 12, bottom: 26, left: 48 };

	const end = $derived(starts.at(-1)?.[0] ?? 1);
	const most = $derived(Math.max(1, ...starts.map(([, due]) => due)));
	const x = (t: number) => PAD.left + (t / end) * (W - PAD.left - PAD.right);
	const y = (n: number) => PAD.top + (1 - n / most) * (H - PAD.top - PAD.bottom);
	const path = (column: 1 | 2) =>
		starts.map((row, i) => `${i === 0 ? 'M' : 'L'}${x(row[0])} ${y(row[column])}`).join(' ');
	const seconds = (t: number) => `${t < 10 ? t.toFixed(1) : Math.round(t)} s`;

	let at = $state<number | null>(null);
	const point = $derived(at === null ? null : starts[at]);

	function hover(e: PointerEvent & { currentTarget: SVGSVGElement }) {
		const box = e.currentTarget.getBoundingClientRect();
		const t = ((((e.clientX - box.left) / box.width) * W - PAD.left) / (W - PAD.left - PAD.right)) * end;
		at = Math.min(starts.length - 1, Math.max(0, Math.round((t / end) * (starts.length - 1))));
	}
</script>

{#if starts.length > 0}
	<figure bind:clientWidth={W}>
		<figcaption>
			<strong>Users started</strong>
			<span><i class="due"></i>Due</span>
			<span><i class="started"></i>Started</span>
			<output>
				{#if point}{seconds(point[0])}: {point[1].toLocaleString('en')} due, {point[2].toLocaleString('en')} started{/if}
			</output>
		</figcaption>
		<svg
			viewBox="0 0 {W} {H}"
			role="img"
			aria-label="Users due and users started over time"
			onpointermove={hover}
			onpointerleave={() => (at = null)}
		>
			<line class="grid" x1={PAD.left} x2={W - PAD.right} y1={y(most)} y2={y(most)} />
			<line class="grid" x1={PAD.left} x2={W - PAD.right} y1={y(0)} y2={y(0)} />
			<text x={PAD.left - 8} y={y(most) + 4} text-anchor="end">{most.toLocaleString('en')}</text>
			<text x={PAD.left - 8} y={y(0) + 4} text-anchor="end">0</text>
			<text x={x(0)} y={H - 6}>0 s</text>
			<text x={x(end)} y={H - 6} text-anchor="end">{seconds(end)}</text>
			<path class="started" d={path(2)} />
			<path class="due" d={path(1)} />
			{#if point}
				<line class="cross" x1={x(point[0])} x2={x(point[0])} y1={PAD.top} y2={y(0)} />
				<circle cx={x(point[0])} cy={y(point[2])} r="4" />
			{/if}
		</svg>
		<details>
			<summary>As a table</summary>
			<table>
				<thead><tr><th>Time</th><th>Due</th><th>Started</th></tr></thead>
				<tbody>
					{#each starts.filter((_, i) => i % 4 === 0) as [t, due, started] (t)}
						<tr><td>{seconds(t)}</td><td>{due.toLocaleString('en')}</td><td>{started.toLocaleString('en')}</td></tr>
					{/each}
				</tbody>
			</table>
		</details>
	</figure>
{/if}

<style>
	figure {
		margin: 0;
	}
	figcaption {
		display: flex;
		flex-wrap: wrap;
		gap: 0.4rem 1rem;
		align-items: center;
		color: #475569;
		font-size: 0.8rem;
	}
	figcaption strong {
		color: #111827;
		font-size: 0.9rem;
	}
	output {
		margin-left: auto;
		min-height: 1.2em;
		font-variant-numeric: tabular-nums;
	}
	i {
		display: inline-block;
		width: 1.4rem;
		margin-right: 0.4rem;
		border-top: 2px solid;
		vertical-align: middle;
	}
	i.due {
		border-color: #334155;
		border-top-style: dashed;
	}
	i.started {
		border-color: var(--accent);
		border-top-width: 4px;
	}
	svg {
		display: block;
		width: 100%;
		height: auto;
		touch-action: pan-y;
	}
	path {
		fill: none;
		stroke-linejoin: round;
	}
	/* Started is drawn wider, below the plan, so both show when they agree. */
	path.started {
		stroke: var(--accent);
		stroke-width: 5;
		stroke-linecap: round;
	}
	path.due {
		stroke: #334155;
		stroke-width: 1.5;
		stroke-dasharray: 5 4;
	}
	circle {
		fill: var(--accent);
		stroke: white;
		stroke-width: 2;
	}
	.grid {
		stroke: #e5e7eb;
	}
	.cross {
		stroke: #94a3b8;
	}
	text {
		fill: #64748b;
		font-size: 11px;
	}
	details {
		color: #64748b;
		font-size: 0.8rem;
	}
	summary {
		cursor: pointer;
	}
	td,
	th {
		padding: 0.2rem 1.5rem 0.2rem 0;
		text-align: left;
		font-variant-numeric: tabular-nums;
	}
</style>
