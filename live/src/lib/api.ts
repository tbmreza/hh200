import type {
	LiveRun,
	QuestionDetail,
	QuestionsResponse,
	Run,
	RunDetail,
	RunPlan,
	RunRequest,
	RunSignal,
	RunsResponse,
	StartRunResponse,
} from '$lib/types';

type FetchLike = typeof fetch;

async function asJson<T>(res: Response): Promise<T> {
	if (!res.ok) {
		const body = await res.json().catch(() => null);
		const reason = typeof body?.error === 'string' ? body.error : `${res.url} returned HTTP ${res.status}`;
		throw new Error(reason);
	}
	return res.json() as Promise<T>;
}

export async function listRuns(fetchImpl: FetchLike = fetch): Promise<Run[]> {
	const res = await fetchImpl('/api/runs');
	const json = await asJson<RunsResponse>(res);
	return json.runs;
}

export async function getRun(id: number, fetchImpl: FetchLike = fetch): Promise<RunDetail> {
	const res = await fetchImpl(`/api/runs/${id}`);
	return asJson<RunDetail>(res);
}

export async function listQuestions(fetchImpl: FetchLike = fetch): Promise<QuestionsResponse> {
	return asJson<QuestionsResponse>(await fetchImpl('/api/questions'));
}

export async function getQuestion(
	path: string,
	fetchImpl: FetchLike = fetch
): Promise<QuestionDetail> {
	return asJson<QuestionDetail>(
		await fetchImpl(`/api/question?path=${encodeURIComponent(path)}`)
	);
}

// Write an `agreed:` line below a line of the document, or delete the one it
// has. `within` agrees to another value of that line, which is written too. `source` is the document as it was shown: the server refuses if the file
// has changed since.
export async function setAgreed(
	request: { path: string; source: string; line: string; agreed: boolean; within?: string },
	fetchImpl: FetchLike = fetch
): Promise<QuestionDetail> {
	return asJson<QuestionDetail>(
		await fetchImpl('/api/question/agree', {
			method: 'POST',
			headers: { 'Content-Type': 'application/json' },
			body: JSON.stringify(request),
		})
	);
}

export async function getLiveRun(fetchImpl: FetchLike = fetch): Promise<LiveRun> {
	const res = await fetchImpl('/api/runs/live');
	return asJson<LiveRun>(res);
}

export async function sendSignal(signal: RunSignal, fetchImpl: FetchLike = fetch): Promise<void> {
	const res = await fetchImpl('/api/sig', {
		method: 'POST',
		headers: { 'Content-Type': 'text/plain' },
		body: signal,
	});
	await asJson(res);
}

export async function planRun(req: RunRequest, fetchImpl: FetchLike = fetch): Promise<RunPlan> {
	const res = await fetchImpl('/api/run/plan', {
		method: 'POST',
		headers: { 'Content-Type': 'application/json' },
		body: JSON.stringify(req),
	});
	return asJson<RunPlan>(res);
}

export async function startRun(
	req: RunRequest,
	fetchImpl: FetchLike = fetch
): Promise<StartRunResponse> {
	const res = await fetchImpl('/api/run', {
		method: 'POST',
		headers: { 'Content-Type': 'application/json' },
		body: JSON.stringify(req),
	});
	return asJson<StartRunResponse>(res);
}
