import { error } from '@sveltejs/kit';
import type { LoadEvent } from '@sveltejs/kit';
import { getQuestion } from '$lib/api';

export const prerender = false;

export async function load({ fetch, url }: LoadEvent) {
	const path = url.searchParams.get('path') ?? '';
	try {
		return { path, question: await getQuestion(path, fetch) };
	} catch (e) {
		throw error(404, e instanceof Error ? e.message : String(e));
	}
}
