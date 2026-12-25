<script lang="ts">
	import favicon from '$lib/assets/favicon.svg';
	import { page } from '$app/state';

	let { children } = $props();

	const path = $derived(page.url.pathname);
	const current = (here: boolean) => (here ? 'page' : undefined);
</script>

<svelte:head>
	<link rel="icon" href={favicon} />
</svelte:head>

<div class="app-shell">
	<aside class="sidebar">
		<a class="brand" href="/" aria-label="hh200 dashboard home">
			<span class="brand-mark">H</span>
			<span>
				<strong>hh200</strong>
				<small>Load workspace</small>
			</span>
		</a>

		<nav aria-label="Primary navigation">
			<p class="nav-label">Workspace</p>
			<a href="/" class="nav-link" aria-current={current(path === '/' || path === '/question')}>
				<span class="nav-icon">?</span>
				<span>Questions</span>
			</a>
			<a href="/runs" class="nav-link" aria-current={current(path.startsWith('/runs') && path !== '/runs/live')}>
				<span class="nav-icon">▦</span>
				<span>Runs</span>
			</a>
			<a href="/runs/live" class="nav-link" aria-current={current(path === '/runs/live')}>
				<span class="nav-icon">◉</span>
				<span>Live monitor</span>
				<span class="nav-status">Soon</span>
			</a>
			<a href="/run" class="nav-link" aria-current={current(path === '/run')}>
				<span class="nav-icon">+</span>
				<span>New run</span>
			</a>
		</nav>
	</aside>

	<div class="content-shell">
		<header class="topbar">
			<div>
				<span class="topbar-kicker">Operations console</span>
				<span class="topbar-title">Performance workspace</span>
			</div>
		</header>
		<main>
			{@render children()}
		</main>
	</div>
</div>

<style>
	:global(*) {
		box-sizing: border-box;
	}

	/* The accent colour, in one place. `accent` fails contrast as text on white:
	   use `accent-text` there. The favicon can't read these; it repeats them. */
	:global(:root) {
		--accent: #ff6c37;
		--accent-text: #c2410c;
		--accent-strong: #9a3412;
		--accent-soft: #fff1eb;
		--accent-border: #ffd0bd;
	}

	:global(html) {
		background: #f5f7fb;
	}

	:global(body) {
		margin: 0;
		color: #172033;
		font-family:
			Inter, ui-sans-serif, system-ui, -apple-system, BlinkMacSystemFont, "Segoe UI", sans-serif;
		-webkit-font-smoothing: antialiased;
	}

	:global(button),
	:global(input) {
		font: inherit;
	}

	:global(a) {
		color: inherit;
	}

	:global(.button) {
		padding: 0.5rem 0.9rem;
		border: 1px solid #cbd5e1;
		border-radius: 0.6rem;
		background: white;
		color: #334155;
		font-size: 0.84rem;
		font-weight: 600;
		cursor: pointer;
		transition: background 150ms ease, border-color 150ms ease;
	}

	:global(.button:hover:not(:disabled)) {
		border-color: var(--accent);
		background: var(--accent-soft);
	}

	:global(.button.primary) {
		padding: 0.65rem 1.75rem;
		border-color: var(--accent-text);
		background: var(--accent-text);
		color: white;
	}

	:global(.button.primary:hover:not(:disabled)) {
		border-color: var(--accent-strong);
		background: var(--accent-strong);
	}

	:global(.button:disabled) {
		border-color: #e2e8f0;
		background: #e2e8f0;
		color: #64748b;
		cursor: not-allowed;
	}

	:global(:focus-visible) {
		outline: 2px solid var(--accent);
		outline-offset: 2px;
	}

	:global(.card) {
		padding: 1.25rem 1.5rem;
		border: 1px solid #e6eaf1;
		border-radius: 1rem;
		background: white;
		box-shadow: 0 10px 28px #17203308;
	}

	.app-shell {
		display: flex;
		min-height: 100vh;
	}

	.sidebar {
		display: flex;
		flex: 0 0 248px;
		flex-direction: column;
		padding: 1.75rem 1rem 1.25rem;
		background: #111827;
		color: #cbd5e1;
	}

	.brand {
		display: flex;
		align-items: center;
		gap: 0.75rem;
		padding: 0 0.75rem 2.5rem;
		color: white;
		text-decoration: none;
	}

	.brand-mark {
		display: grid;
		width: 2.25rem;
		height: 2.25rem;
		place-items: center;
		border-radius: 0.75rem;
		background: linear-gradient(135deg, var(--accent), var(--accent-text));
		font-size: 1.15rem;
		font-weight: 800;
		box-shadow: 0 8px 20px #ff6c3744;
	}

	.brand strong,
	.brand small {
		display: block;
	}

	.brand strong {
		font-size: 1.05rem;
		letter-spacing: -0.02em;
	}

	.brand small {
		margin-top: 0.15rem;
		color: #94a3b8;
		font-size: 0.7rem;
	}

	.nav-label {
		margin: 0 0 0.65rem 0.75rem;
		color: #64748b;
		font-size: 0.68rem;
		font-weight: 700;
		letter-spacing: 0.12em;
		text-transform: uppercase;
	}

	.nav-link {
		display: flex;
		align-items: center;
		gap: 0.7rem;
		margin: 0.25rem 0;
		padding: 0.75rem;
		border-radius: 0.65rem;
		color: #94a3b8;
		font-size: 0.88rem;
		text-decoration: none;
		transition: background 150ms ease, color 150ms ease;
	}

	.nav-link:hover,
	.nav-link:focus-visible,
	.nav-link[aria-current] {
		background: #1e293b;
		color: white;
	}

	.nav-icon {
		width: 1.25rem;
		color: var(--accent);
		font-size: 1rem;
		text-align: center;
	}

	.nav-status {
		margin-left: auto;
		padding: 0.15rem 0.4rem;
		border: 1px solid #334155;
		border-radius: 999px;
		color: #64748b;
		font-size: 0.62rem;
	}

	.content-shell {
		min-width: 0;
		flex: 1;
	}

	.topbar {
		display: flex;
		align-items: center;
		justify-content: space-between;
		min-height: 74px;
		padding: 1rem clamp(1.25rem, 4vw, 3.5rem);
		border-bottom: 1px solid #e6eaf1;
		background: #ffffffcc;
	}

	.topbar-kicker,
	.topbar-title {
		display: block;
	}

	.topbar-kicker {
		margin-bottom: 0.2rem;
		color: var(--accent-text);
		font-size: 0.65rem;
		font-weight: 800;
		letter-spacing: 0.12em;
		text-transform: uppercase;
	}

	.topbar-title {
		color: #475569;
		font-size: 0.8rem;
	}

	:global(main) {
		width: min(1180px, 100%);
		margin: 0 auto;
		padding: clamp(1.5rem, 4vw, 3.25rem) clamp(1.25rem, 4vw, 3.5rem);
	}

	:global(h1) {
		margin: 0 0 1.5rem;
		color: #111827;
		font-size: clamp(1.8rem, 3vw, 2.5rem);
		letter-spacing: -0.045em;
	}

	:global(h2) {
		color: #1e293b;
		font-size: 1.05rem;
		letter-spacing: -0.02em;
	}

	@media (max-width: 700px) {
		.sidebar {
			flex-basis: 68px;
			align-items: center;
			padding-inline: 0.5rem;
		}

		.brand {
			padding-inline: 0;
		}

		.brand strong,
		.brand small,
		.nav-label,
		.nav-link span:not(.nav-icon) {
			display: none;
		}

		.nav-link {
			justify-content: center;
			width: 48px;
		}

		.topbar {
			padding-inline: 1.25rem;
		}
	}
</style>
