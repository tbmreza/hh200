import type { LoadEvent } from '@sveltejs/kit';
import { listQuestions } from '$lib/api';

export const prerender = false;

export async function load({ fetch }: LoadEvent) {
	return listQuestions(fetch);
}
