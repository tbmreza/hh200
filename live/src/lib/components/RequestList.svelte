<script lang="ts">
	import type { Request } from '$lib/types';
	import { decodeContent } from '$lib/export';

	let { requests }: { requests: Request[] } = $props();

	let expanded = $state<Record<number, boolean>>({});

	function toggle(id: number) {
		expanded[id] = !expanded[id];
	}
</script>

{#if requests.length === 0}
	<p>No requests recorded.</p>
{:else}
	<div class="table-wrap">
	<table>
		<thead>
			<tr>
				<th>Seq</th>
				<th>Method</th>
				<th>URL</th>
				<th>Status</th>
				<th>Duration (ms)</th>
				<th>Bytes in</th>
				<th>Bytes out</th>
				<th>Worker</th>
				<th></th>
			</tr>
		</thead>
		<tbody>
			{#each requests as request (request.id)}
				<tr>
					<td>{request.seq}</td>
					<td>{request.method}</td>
					<td class="url">{request.url}</td>
					<td>{request.status_code ?? '—'}</td>
					<td>{request.duration_ms?.toFixed(1) ?? '—'}</td>
					<td>{request.bytes_in ?? '—'}</td>
					<td>{request.bytes_out ?? '—'}</td>
					<td>{request.worker_id ?? '—'}</td>
					<td>
						<button class="button" onclick={() => toggle(request.id)}>
							{expanded[request.id] ? 'hide' : 'show'}
						</button>
					</td>
				</tr>
				{#if expanded[request.id]}
					<tr>
						<td class="detail" colspan="9">
							{#if request.error}
								<p class="error">error: {request.error}</p>
							{/if}
							{#each request.headers as header (header.id)}
								<div class="kv">
									<span class="dir">{header.direction}</span>
									<strong>{header.name}:</strong> {header.value}
								</div>
							{/each}
							{#each request.bodies as body (body.id)}
								<div class="body">
									<span class="dir">{body.direction} body</span>
									{#if body.truncated}<em>(truncated)</em>{/if}
									<pre>{decodeContent(body.content)}</pre>
								</div>
							{/each}
						</td>
					</tr>
				{/if}
			{/each}
		</tbody>
	</table>
	</div>
{/if}

<style>
	.table-wrap {
		overflow-x: auto;
		border: 1px solid #e6eaf1;
		border-radius: 1rem;
		background: white;
		box-shadow: 0 10px 28px #17203308;
	}
	table {
		width: 100%;
		border-collapse: collapse;
	}
	th,
	td {
		padding: 0.6rem 0.7rem;
		border-bottom: 1px solid #eef1f5;
		text-align: left;
		white-space: nowrap;
	}
	th {
		background: #f8fafc;
		color: #64748b;
		font-size: 0.68rem;
		font-weight: 800;
		text-transform: uppercase;
	}
	td {
		color: #334155;
		font-size: 0.82rem;
		font-variant-numeric: tabular-nums;
	}
	tbody tr:last-child td {
		border-bottom: 0;
	}
	td .button {
		padding: 0.2rem 0.6rem;
		font-size: 0.75rem;
	}
	.url {
		min-width: 11rem;
		white-space: normal;
		overflow-wrap: anywhere;
	}
	.detail {
		padding: 1rem 1.25rem;
		background: #f8fafc;
		white-space: normal;
	}
	.error {
		margin: 0 0 0.75rem;
		color: #b91c1c;
		overflow-wrap: anywhere;
	}
	.dir {
		display: inline-block;
		min-width: 5rem;
		margin-right: 0.5rem;
		color: #64748b;
		font-size: 0.72rem;
	}
	.kv {
		padding: 0.1rem 0;
		font-family: ui-monospace, monospace;
		overflow-wrap: anywhere;
	}
	.body {
		margin-top: 0.75rem;
	}
	pre {
		margin: 0.35rem 0 0;
		padding: 0.6rem 0.75rem;
		border: 1px solid #e6eaf1;
		border-radius: 0.5rem;
		background: white;
		white-space: pre-wrap;
		word-break: break-all;
	}
</style>
