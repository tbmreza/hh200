<script lang="ts">
	import type { Line } from '$lib/types';
	import { inWords, isAgreed, parseSeconds } from '$lib/questions';

	let {
		words,
		lines,
		fileWithin,
		typed = $bindable(),
		busy,
		onagree,
	}: {
		words: string | null;
		lines: Line[];
		fileWithin: number; // seconds
		typed: string | null; // another `within` to try, as typed
		busy: boolean;
		onagree: (line: Line, agreed: boolean) => Promise<void>;
	} = $props();

	const presets: [seconds: number, label: string][] = [
		[0, 'Same instant'],
		[1, '1 s'],
		[10, '10 s'],
		[60, '60 s'],
	];
	const seconds = $derived(typed === null ? fileWithin : parseSeconds(typed));
	const invalid = $derived(seconds === null);
	const tried = $derived(seconds !== null && seconds !== fileWithin);

	const showsBox = (line: Line) =>
		line.name === 'within' ? !invalid && (tried || line.difference !== 'same' || line.agreement !== null) : line.difference !== 'same' || line.agreement !== null;

	function note(line: Line): string {
		const trying = line.name === 'within' && tried;
		const { agreement } = line;
		if (agreement?.covers) {
			return `${agreement.by ? `By ${agreement.by}, ` : ''}${agreement.at}. Untick to delete this from the file.`;
		}
		if (trying) return `The file still says ${fileWithin} s. Ticking writes ${seconds} s and the time now.`;
		if (agreement) return `${agreement.by ?? 'They'} agreed to ${agreement.value} at ${agreement.at}. Ticking replaces that.`;
		return 'Ticking writes the time now to the file.';
	}

	async function toggle(box: HTMLInputElement, line: Line) {
		const wanted = box.checked;
		// The box shows what the file says, not what was clicked.
		box.checked = !wanted;
		await onagree(line, wanted);
	}
</script>

{#each lines as line (line.name)}
	<section>
		<div class="pair">
			<div>
				<span class="label">The words</span>
				<strong>{words ?? 'Not in the question'}</strong>
			</div>
			<div>
				<span class="label">Our test</span>
				<strong>{inWords(line)}</strong>
			</div>
		</div>
		{#if line.name === 'within'}
			<div class="try">
				<label for="within">Try</label>
				<input
					id="within"
					inputmode="numeric"
					autocomplete="off"
					aria-invalid={invalid}
					value={typed ?? fileWithin}
					oninput={(e) => (typed = e.currentTarget.value)}
				/>
				<span>seconds</span>
				{#each presets as [n, label] (n)}
					<button type="button" aria-pressed={seconds === n} onclick={() => (typed = String(n))}>{label}</button>
				{/each}
			</div>
			{#if invalid}<p class="invalid" role="alert">Type whole seconds, from 0 to 600.</p>{/if}
		{/if}
		{#if showsBox(line)}
			<label class="agree">
				<input
					type="checkbox"
					checked={isAgreed(line)}
					aria-disabled={busy}
					onchange={(e) => toggle(e.currentTarget, line)}
				/>
				<span>
					<strong>Agreed: {inWords(line)}</strong>
					<small>{note(line)}</small>
				</span>
			</label>
		{:else if line.name !== 'within' || !invalid}
			<p>Nothing to agree here.</p>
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
		grid-template-columns: 1fr 1fr;
		gap: 1rem;
	}
	.pair strong {
		display: block;
		color: #111827;
		font-size: 1.25rem;
	}
	.label {
		color: #64748b;
		font-size: 0.85rem;
	}
	.try {
		display: flex;
		flex-wrap: wrap;
		gap: 0.6rem;
		align-items: center;
		margin-top: 1.25rem;
	}
	.try input {
		width: 5rem;
		padding: 0.5rem 0.7rem;
		border: 2px solid var(--accent);
		border-radius: 0.6rem;
		font: inherit;
		font-size: 1.15rem;
		font-weight: 700;
	}
	.try button {
		min-height: 2.6rem;
		padding: 0 0.95rem;
		border: 1px solid #c5cedb;
		border-radius: 0.6rem;
		background: white;
		color: #111827;
		font: inherit;
		font-weight: 600;
		cursor: pointer;
	}
	.try span {
		margin-right: 0.6rem;
	}
	.try button[aria-pressed='true'] {
		border-color: #111827;
		background: #111827;
		color: white;
	}
	p {
		margin: 1rem 0 0;
		color: #64748b;
	}
	.invalid {
		color: #b91c1c;
	}
	.agree {
		display: flex;
		gap: 0.85rem;
		align-items: flex-start;
		margin-top: 1.25rem;
		padding: 1rem 1.1rem;
		border: 1px solid #c5cedb;
		border-radius: 0.75rem;
		background: #f5f7fb;
		cursor: pointer;
	}
	.agree input {
		flex: none;
		width: 1.5rem;
		height: 1.5rem;
		margin: 0;
		accent-color: #c2410c;
		cursor: pointer;
	}
	.agree strong {
		color: #111827;
		font-size: 1.05rem;
	}
	.agree small {
		display: block;
		margin-top: 0.15rem;
		color: #526077;
		font-size: 0.9rem;
	}
	@media (max-width: 700px) {
		.pair {
			grid-template-columns: 1fr;
		}
	}
</style>
