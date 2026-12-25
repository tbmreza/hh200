<script lang="ts">
	import type { Line } from '$lib/types';
	import { consequences, differenceLabel, inWords, isAgreed, lineTone } from '$lib/questions';

	let {
		words,
		lines,
		busy,
		onagree,
	}: {
		words: string | null;
		lines: Line[];
		busy: boolean;
		onagree: (line: Line, agreed: boolean) => Promise<void>;
	} = $props();

	async function toggle(box: HTMLInputElement, line: Line) {
		const wanted = box.checked;
		// The box shows what the file says, not what was clicked.
		box.checked = !wanted;
		await onagree(line, wanted);
	}
</script>

{#each lines as line (line.text)}
	<section>
		<div class="pair">
			<div>
				<span class="label">The words</span>
				<strong>{words ?? 'Not in the question'}</strong>
			</div>
			<div>
				<span class="label">Our test</span>
				<strong>{inWords(line)}</strong>
				<code>{line.text}</code>
			</div>
			<span class="chip {lineTone(line)}">{differenceLabel[lineTone(line)]}</span>
		</div>
		{#if line.difference === 'same'}
			<p>Nothing to agree here.</p>
		{:else}
			<dl>
				{#each consequences(line) as [label, text] (label)}
					<dt>{label}</dt>
					<dd>{text}</dd>
				{/each}
			</dl>
			<label class="agree">
				<input
					type="checkbox"
					checked={isAgreed(line)}
					aria-disabled={busy}
					onchange={(e) => toggle(e.currentTarget, line)}
				/>
				<span>
					<strong>Agreed: {inWords(line)}</strong>
					<small>
						{#if line.agreement?.covers}
							{line.agreement.by ? `By ${line.agreement.by}, ` : ''}{line.agreement.at}. Unticking deletes this from the file.
						{:else if line.agreement}
							{line.agreement.by ?? 'They'} agreed to {line.agreement.value} at {line.agreement.at}, not to this.
							Ticking replaces that with the time now.
						{:else}
							Ticking writes the time to the file, below <code>{line.text}</code>.
						{/if}
					</small>
				</span>
			</label>
		{/if}
	</section>
{/each}

<style>
	section + section {
		margin-top: 1.25rem;
		padding-top: 1.25rem;
		border-top: 1px solid #e6eaf1;
	}
	.pair {
		display: grid;
		grid-template-columns: 1fr 1fr auto;
		gap: 1rem;
		align-items: start;
	}
	.pair strong {
		display: block;
		color: #111827;
		font-size: 1.15rem;
	}
	.label {
		color: #64748b;
		font-size: 0.8rem;
	}
	.chip {
		padding: 0.2rem 0.65rem;
		border-radius: 999px;
		font-size: 0.78rem;
		font-weight: 700;
	}
	.same {
		background: #e2e8f0;
		color: #334155;
	}
	.easier {
		background: #ffe1d6;
		color: #9a3412;
	}
	.added {
		background: #dbe7ff;
		color: #1e40af;
	}
	.agreed {
		background: #d9f5e6;
		color: #065f46;
	}
	dl {
		display: grid;
		grid-template-columns: 6rem 1fr;
		gap: 0.5rem 1rem;
		margin: 1rem 0 0;
		font-size: 0.9rem;
	}
	dt,
	p {
		color: #64748b;
	}
	p {
		margin: 0.75rem 0 0;
		font-size: 0.9rem;
	}
	dd {
		margin: 0;
	}
	.agree {
		display: flex;
		gap: 0.75rem;
		align-items: flex-start;
		margin-top: 1rem;
		padding-top: 1rem;
		border-top: 1px solid #eef1f5;
		cursor: pointer;
	}
	.agree input {
		flex: none;
		width: 1.25rem;
		height: 1.25rem;
		margin: 0;
		accent-color: #047857;
		cursor: pointer;
	}
	.agree small {
		display: block;
		margin-top: 0.15rem;
		color: #64748b;
		font-size: 0.82rem;
	}
	code {
		color: #475569;
		font-size: 0.85em;
	}
	@media (max-width: 700px) {
		.pair {
			grid-template-columns: 1fr;
			justify-items: start;
		}
		dl {
			grid-template-columns: 1fr;
			gap: 0.1rem;
		}
		dd {
			margin-bottom: 0.6rem;
		}
	}
</style>
