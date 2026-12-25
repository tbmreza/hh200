<script lang="ts">
	import type { AskedPart, Reading } from '$lib/types';
	import { phraseTag } from '$lib/questions';

	// Without `onselect`, the phrases are plain text.
	let {
		reading,
		selected = null,
		onselect,
		onhover,
	}: {
		reading: Reading;
		selected?: AskedPart | null;
		onselect?: (part: AskedPart) => void;
		onhover?: (part: AskedPart | null) => void; // null when the pointer leaves
	} = $props();
</script>

{#each reading.asked as parts, i (i)}
	<blockquote>
		{#each parts as part, j (j)}
			{#if part.about}
				{@const tag = phraseTag(part, reading.lines)}
				{#if onselect}
					<button
						type="button"
						class="phrase {tag.tone}"
						aria-pressed={selected === part}
						onmouseenter={() => onhover?.(part)}
						onmouseleave={() => onhover?.(null)}
						onfocus={() => onselect(part)}
						onclick={() => onselect(part)}
					>
						{part.text}<small>{tag.label}</small>
					</button>
				{:else}
					<span class="phrase {tag.tone}">{part.text}<small>{tag.label}</small></span>
				{/if}
			{:else}<span>{part.text}</span>{/if}
		{/each}
	</blockquote>
{/each}

<style>
	blockquote {
		margin: 0 0 1rem;
		color: #111827;
		font-size: clamp(1.2rem, 2.4vw, 1.75rem);
		font-weight: 700;
		letter-spacing: -0.02em;
		line-height: 1.35;
		white-space: pre-wrap;
	}
	.phrase {
		display: inline-flex;
		flex-direction: column;
		margin: 0.15rem 0;
		padding: 0.15rem 0.55rem 0.35rem;
		border: 2px solid transparent;
		border-radius: 0.6rem;
		font: inherit;
		letter-spacing: inherit;
		text-align: left;
		vertical-align: baseline;
		white-space: normal;
	}
	button.phrase {
		cursor: pointer;
	}
	.phrase[aria-pressed='true'] {
		border-color: #111827;
	}
	small {
		font-size: 0.8rem;
		font-weight: 600;
		letter-spacing: 0;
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
</style>
