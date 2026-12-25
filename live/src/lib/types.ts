// `started_at` and `ended_at` are Unix epoch **seconds**, matching the
// Haskell backend's `unixepoch('now')` and the `* 1000` conversion in the UI.

export type RunStatus = 'running' | 'completed' | 'failed' | 'inconclusive' | 'cancelled';

export type Run = {
	id: number;
	name: string;
	status: RunStatus;
	script_path: string;
	concurrency: number;
	rate_limit: number;
	started_at: number;
	ended_at: number | null;
	control_socket: string;
};

export type RunsResponse = {
	runs: Run[];
};

// Live control state mirrors the backend's `RunState` (Running/Paused/Stopped),
// distinct from the persisted `status` lifecycle above.
export type RunControlState = 'running' | 'paused' | 'stopped';

export type RunSignal = 'pause' | 'resume' | 'stop';

export type HeaderDirection = 'request' | 'response';

export type RequestHeader = {
	id: number;
	direction: HeaderDirection;
	name: string;
	value: string;
};

export type RequestBody = {
	id: number;
	direction: HeaderDirection;
	content: string | null; // Prisma `Bytes` serializes to a base64 string over JSON
	truncated: boolean;
};

export type Request = {
	id: number;
	seq: number;
	sent_at: number;
	duration_ms: number | null;
	method: string;
	url: string;
	status_code: number | null;
	error: string | null;
	bytes_in: number | null;
	bytes_out: number | null;
	worker_id: number | null;
	headers: RequestHeader[];
	bodies: RequestBody[];
};

// A spec of a [Load] run, and what the run measured.
export type Check = { line: string; measured: string; holds: boolean };

export type Verdict = {
	outcome: 'passed' | 'failed' | 'inconclusive';
	reasons: string[]; // what hh200's own side did wrong
	checks: Check[];
	latestMs: number;
	openAtOnce: number;
	starts: [seconds: number, due: number, started: number][];
};

// How a line of the script differs from the words it stands for.
export type Difference = 'same' | 'easier' | 'added';

export type Line = {
	name: string; // users, within, failed, p95: what a phrase links to
	text: string;
	linked: boolean;
	difference: Difference;
	agreement: { value: string; by: string | null; at: string; covers: boolean } | null;
};

export type AskedPart = { text: string; about?: string[] };

export type Reading = {
	title: string;
	error: string | null;
	asked: AskedPart[][];
	users: number | null;
	withinMs: number | null;
	lines: Line[];
};

// What a run says about its question, as the document was when it ran.
export type Answer = {
	run: Run;
	verdict: Verdict | null;
	question: Reading | null;
	requestCount: number;
	sameScript: boolean;
};

export type QuestionSummary = Reading & { path: string; runCount: number; runs: Answer[] };

export type QuestionDetail = QuestionSummary & { source: string };

export type QuestionsResponse = {
	root: string;
	complete: boolean; // false when there were too many directories to search
	questions: QuestionSummary[];
};

export type RunDetail = Answer & {
	requests: Request[];
	script: string | null;
};

export type LiveRun = {
	run: Run | null;
	state: RunControlState;
};

export type SseEvent =
	| { kind: 'NoNews' }
	| { kind: 'NewRow'; run: Run }
	| { kind: 'UpdateRow'; id: number; patch: Partial<Run> };

// A value the backend can compute now, or a gap it cannot fill yet.
export type Foreseeable<T> =
	| { known: true; value: T }
	| { known: false; reason: string };

export type RunRequest = {
	name: string;
	script: string;
	nvu: number;
	duration: number;
	rampUp: number; // seconds to ramp 0 -> nvu; 0 = instant
};

export type ScriptError = {
	line: number;
	column: number;
	message: string;
};

// Response of POST /api/run/plan. Only the validation fields are guaranteed;
// the foresee fields are absent when the script is invalid.
export type RunPlan = {
	scriptValid: boolean;
	errors: ScriptError[];
	inFlightCeiling?: number;
	wallClock?: string;
	rateLimit?: Foreseeable<number>;
	totalRequests?: Foreseeable<number>;
	rateLimitSource?: string;
	callItems?: number;
};

export type StartRunResponse = {
	id: number;
};
