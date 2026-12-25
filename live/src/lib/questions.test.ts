import { describe, expect, test } from 'bun:test';
import type { Answer, Line, Reading, Verdict } from './types';
import { answerToHtml } from './export';
import { inWords, loadLines, notShown, overdue, parseSeconds, phraseTag, readiness, summarize, trying } from './questions';

const line = (text: string, difference: Line['difference'], agreement: Line['agreement'] = null): Line => ({
	name: text.match(/^\w+/)![0],
	text,
	linked: true,
	difference,
	agreement,
});
const byDana = (value: string, covers: boolean) => ({ value, by: 'Dana', at: '2026-12-25', covers });

const reading = (lines: Line[]): Reading => ({
	title: 'Payday?',
	error: null,
	asked: [[{ text: 'It has to ' }, { text: 'work', about: ['failed', 'p95'] }, { text: ' ' }, { text: 'at <once>', about: ['within'] }]],
	users: 1200,
	withinMs: 10_000,
	lines,
});

const verdict = (outcome: Verdict['outcome'], more: Partial<Verdict> = {}): Verdict => ({
	outcome,
	reasons: [],
	checks: [
		{ line: 'failed == 0', measured: '0 of 1,200 users failed', holds: true },
		{ line: 'p95 <= 1s', measured: '203 ms, over 1,200 requests', holds: outcome === 'passed' },
	],
	latestMs: 12,
	openAtOnce: 30,
	starts: [],
	...more,
});

const answer = (v: Verdict | null, lines: Line[], status: Answer['run']['status'] = 'completed'): Answer => ({
	run: { id: 7, name: 'a', status, script_path: '/a.hhs.md', concurrency: 1200, rate_limit: 0, started_at: 1000, ended_at: null, control_socket: '' },
	verdict: v,
	question: reading(lines),
	requestCount: 12,
	sameScript: true,
});

const easier = line('within: 10s', 'easier');
const added = line('p95 <= 1s', 'added');
const same = line('failed == 0', 'same');

describe('a line in plain words', () => {
	test.each([
		['users: 1200', '1,200 users'],
		['users: 1', '1 user'],
		['within: 0s', 'at the same instant'],
		['within: 500ms', 'within 500 ms'],
		['failed == 0', 'nobody fails'],
		['failed <= 0%', 'nobody fails'],
		['failed <= 1%', 'at most 1% fail'],
		['failed < 5', 'fewer than 5 fail'],
		['p95 <= 1s', '95% answered within 1 s'],
		['p99 < 2m', '99% answered in under 2 m'],
	])('%s', (text, words) => expect(inWords(line(text, 'same'))).toBe(words));
});

describe('before a run', () => {
	test('a phrase shows its most different line, until that is agreed', () => {
		const work = { text: 'work', about: ['failed', 'p95'] };
		expect(phraseTag(work, [same, added])).toEqual({ tone: 'added', label: '95% answered within 1 s, added' });
		expect(phraseTag(work, [same, line('p95 <= 1s', 'added', byDana('1s', true))]).tone).toBe('agreed');
		expect(phraseTag(work, [same, line('p95 <= 1s', 'added', byDana('2s', false))]).tone).toBe('added');
		expect(phraseTag(work, [same])).toEqual({ tone: 'same', label: 'same' });
	});

	test('it says what still needs agreement', () => {
		expect(readiness(reading([same, easier, added]))).toStartWith('2 differences need agreement');
		expect(readiness(reading([same, added]))).toStartWith('One difference needs agreement');
		expect(readiness(reading([same, line('within: 10s', 'easier', byDana('10s', true))]))).toStartWith('Every difference is agreed');
		expect(readiness(reading([same]))).toStartWith('The test does what the words say');
		expect(readiness(reading([]))).toContain('no [Load]');
	});

	test('trying another number shows it as not agreed, until it is the file’s', () => {
		const asked = reading([same, line('within: 10s', 'easier', byDana('10s', true))]);
		const tried = trying(asked, 1);
		expect(tried.lines[1]).toMatchObject({ text: 'within: 1s', difference: 'easier', agreement: { covers: false } });
		expect(readiness(tried)).toStartWith('One difference');
		expect(trying(asked, 0).lines[1]!.difference).toBe('same');
		expect(trying(asked, 10)).toBe(asked);
		expect(trying(asked, null)).toBe(asked);
	});

	test('only whole seconds up to 600 can be tried', () => {
		expect(['0', ' 60 ', '600', '601', '', '1.5', '-1', '5s'].map(parseSeconds)).toEqual([0, 60, 600, null, null, null, null, null]);
	});

	test('the file’s load lines are found among the rest', () => {
		const source = '# A\n[Load]\n\n```hhs\n[Load]\r\nusers: 2\r\n```\n\nText\n\n````hhs\n[Specs]\nfailed == 0\nagreed: 0 at 2026-12-25\n\nPOST http://x/\n[Form]\na: b\n````\n';
		expect(loadLines(source)).toEqual(['[Load]', 'users: 2', '[Specs]', 'failed == 0', 'agreed: 0 at 2026-12-25']);
	});
});

describe('the answer', () => {
	test('is yes only when every difference is agreed', () => {
		expect(summarize(answer(verdict('passed'), [same]))).toMatchObject({ tone: 'yes', headline: 'Yes' });
		expect(summarize(answer(verdict('passed'), [same, line('within: 10s', 'easier', byDana('10s', true))]))).toMatchObject({
			tone: 'yes',
			headline: 'Yes, with the difference agreed',
		});
		expect(summarize(answer(verdict('passed'), [same, easier]))).toMatchObject({
			tone: 'maybe',
			headline: 'Passed, but not agreed: within 10 s',
		});
	});

	test('names the broken check, or what went wrong on our side', () => {
		expect(summarize(answer(verdict('failed'), [same]))).toMatchObject({
			tone: 'no',
			detail: 'p95 <= 1s: 203 ms, over 1,200 requests.',
		});
		const stalled = verdict('inconclusive', { reasons: ['a user started 2,500 ms late'] });
		expect(summarize(answer(stalled, [same]))).toMatchObject({
			tone: 'unknown',
			detail: 'Our side, not the target’s: a user started 2,500 ms late.',
		});
	});

	test('a run that was stopped isn’t called a broken test', () => {
		expect(summarize(answer(verdict('inconclusive'), [same], 'cancelled')).headline).toBe('No answer: the run was stopped');
	});

	test('without a verdict there is none', () => {
		expect(summarize(answer(null, [same], 'running'))).toMatchObject({ tone: 'running', detail: '12 requests so far' });
		expect(summarize(answer(null, [same], 'completed')).tone).toBe('unknown');
	});

	test('a pass says what it doesn’t show, unless everyone came at once', () => {
		const passed = answer(verdict('passed'), [same, easier]);
		expect(notShown(passed)).toContain('More than 30 requests');
		expect(notShown({ ...passed, question: { ...passed.question!, withinMs: 0 } })).toBeNull();
		expect(notShown(answer(verdict('failed'), [same]))).toBeNull();
	});

	test('a run is overdue five minutes after its last user was due', () => {
		const running = answer(null, [same], 'running');
		expect(overdue(running, (1000 + 309) * 1000)).toBe(false);
		expect(overdue(running, (1000 + 311) * 1000)).toBe(true);
	});

	test('the page to send has the words, the test and who agreed, escaped', () => {
		const html = answerToHtml(answer(verdict('passed'), [same, line('within: 10s', 'easier', byDana('10s', true)), added]));
		expect(html).toContain('Passed, but not agreed: 95% answered within 1 s');
		expect(html).toContain('<td>at &lt;once&gt;</td><td>within 10 s</td><td>Agreed by Dana, 2026-12-25</td>');
		expect(html).toContain('<td>95% answered within 1 s</td><td>Not agreed</td>');
		expect(html).toContain('Not shown:');
		expect(html).not.toContain('<once>');
	});
});
