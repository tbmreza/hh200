import type { Answer, AskedPart, Line, Reading } from './types';

const plural = (n: number, noun: string) => `${n.toLocaleString('en')} ${noun}${n === 1 ? '' : 's'}`;

// `10s` as `10 s`, `500ms` as `500 ms`.
const spaced = (duration: string) => duration.replace(/^(\d+)(ms|s|m)$/, '$1 $2');

const valueOf = (line: Line) => line.text.replace(/^[^:<=]*[:<=]+\s*/, '');

// A line of the script in plain words.
export function inWords(line: Line): string {
	const value = spaced(valueOf(line));
	if (line.name === 'users') return plural(Number(value), 'user');
	if (line.name === 'within') return value === '0 s' ? 'at the same instant' : `within ${value}`;
	const fewer = line.text.includes('<') && !line.text.includes('<=');
	if (line.name === 'failed') {
		if (/^0%?$/.test(value)) return 'nobody fails';
		return `${fewer ? 'fewer than' : 'at most'} ${value} fail`;
	}
	return `${line.name.slice(1)}% answered ${fewer ? 'in under' : 'within'} ${value}`;
}

export const isAgreed = (line: Line) => line.agreement?.covers === true;

// Differences nobody has agreed to.
export const notAgreed = (lines: Line[]) =>
	lines.filter((l) => l.difference !== 'same' && !isAgreed(l));

export const linesFor = (part: AskedPart, lines: Line[]) =>
	lines.filter((l) => part.about?.includes(l.name));

export type Tone = 'same' | 'easier' | 'added' | 'agreed';

const toneOf = (line: Line): Tone =>
	line.difference === 'same' ? 'same' : isAgreed(line) ? 'agreed' : line.difference;

// A phrase looks like the most different of its lines, and says what that is.
export function phraseTag(part: AskedPart, lines: Line[]): { tone: Tone; label: string } {
	const mine = linesFor(part, lines);
	for (const tone of ['easier', 'added', 'agreed'] as const) {
		const line = mine.find((l) => toneOf(l) === tone);
		if (line) return { tone, label: `${inWords(line)}, ${tone}` };
	}
	return { tone: 'same', label: 'same' };
}

// The reading with another `within` than the file's, which nobody has agreed to.
export function trying(reading: Reading, seconds: number | null): Reading {
	if (seconds === null || seconds * 1000 === reading.withinMs) return reading;
	const lines = reading.lines.map((line): Line => {
		if (line.name !== 'within') return line;
		return {
			...line,
			text: `within: ${seconds}s`,
			difference: seconds === 0 ? 'same' : line.linked ? 'easier' : 'added',
			agreement: line.agreement && { ...line.agreement, covers: false },
		};
	});
	return { ...reading, lines };
}

// Whole seconds from 0 to 600, or null.
export function parseSeconds(typed: string): number | null {
	const text = typed.trim();
	return /^\d{1,3}$/.test(text) && Number(text) <= 600 ? Number(text) : null;
}

// The [Load] and [Specs] lines of a document, which are what ticking changes.
export function loadLines(source: string): string[] {
	const shown: string[] = [];
	let fence = '';
	let inside = false;
	for (const line of source.split(/\r?\n/)) {
		if (!fence) {
			fence = line.match(/^(`{3,}|~{3,})hhs\s*$/)?.[1] ?? '';
			continue;
		}
		if (line.startsWith(fence)) {
			fence = '';
			inside = false;
			continue;
		}
		if (/^\s*\[(Load|Specs)\]/.test(line)) inside = true;
		else if (/^\s*(\[|[A-Za-z]+\s+(https?:|\{\{))/.test(line)) inside = false;
		if (inside) shown.push(line);
	}
	while (shown.at(-1)?.trim() === '') shown.pop();
	return shown;
}

// What the document still needs before a pass can be a plain yes.
export function readiness(reading: Reading): string {
	const open = notAgreed(reading.lines).length;
	if (reading.lines.length === 0) return 'The script has no [Load], so it runs once and gives no answer.';
	if (open > 0) {
		return open === 1
			? 'One difference needs agreement before the answer can be yes.'
			: `${open} differences need agreement before the answer can be yes.`;
	}
	return reading.lines.some((l) => l.difference !== 'same')
		? 'Every difference is agreed. If the run passes, the answer is yes.'
		: 'The test does what the words say. If the run passes, the answer is yes.';
}

export type Summary = {
	tone: 'yes' | 'maybe' | 'no' | 'unknown' | 'running';
	headline: string;
	detail: string;
};

export function summarize(answer: Answer): Summary {
	const { run, verdict, question } = answer;
	if (!verdict) {
		if (run.status === 'running') {
			return { tone: 'running', headline: 'Running', detail: `${plural(answer.requestCount, 'request')} so far` };
		}
		return { tone: 'unknown', headline: 'No answer', detail: `The run ${run.status}, without a verdict.` };
	}
	const measured = verdict.checks.map((c) => `${c.line}: ${c.measured}`).join('. ');
	if (run.status === 'cancelled') {
		return { tone: 'unknown', headline: 'No answer: the run was stopped', detail: `${measured}.` };
	}
	if (verdict.outcome === 'inconclusive') {
		return {
			tone: 'unknown',
			headline: 'No answer: the test itself went wrong',
			detail: `Our side, not the target’s: ${verdict.reasons.join('; ')}.`,
		};
	}
	if (verdict.outcome === 'failed') {
		const broken = verdict.checks.filter((c) => !c.holds);
		return { tone: 'no', headline: 'No', detail: `${broken.map((c) => `${c.line}: ${c.measured}`).join('. ')}.` };
	}
	const lines = question?.lines ?? [];
	const open = notAgreed(lines);
	if (open.length > 0) {
		return {
			tone: 'maybe',
			headline: `Passed, but not agreed: ${open.map(inWords).join(', ')}`,
			detail: `${measured}.`,
		};
	}
	const agreed = lines.filter((l) => l.difference !== 'same').length;
	return {
		tone: 'yes',
		headline: agreed === 0 ? 'Yes' : `Yes, with the ${agreed === 1 ? 'difference' : `${agreed} differences`} agreed`,
		detail: `${measured}.`,
	};
}

// What a pass doesn't show.
export function notShown(answer: Answer): string | null {
	const { verdict, question } = answer;
	if (verdict?.outcome !== 'passed' || !question?.withinMs) return null;
	return `More than ${plural(verdict.openAtOnce, 'request')} open at the same moment, the most this run had.`;
}

// A run whose time is long up was probably killed: nothing will finish it.
export function overdue(answer: Answer, nowMs: number): boolean {
	const allowed = (answer.question?.withinMs ?? 0) + 5 * 60_000;
	return answer.run.status === 'running' && nowMs - answer.run.started_at * 1000 > allowed;
}

export const questionHref = (path: string) => `/question?path=${encodeURIComponent(path)}`;

export const askedText = (reading: Reading) =>
	reading.asked.map((parts) => parts.map((p) => p.text).join('')).join(' ');
