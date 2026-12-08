import * as assert from 'assert';

/** For failure messages: what came back usually carries catala's own message. */
export function show(value: unknown): string {
  const s = JSON.stringify(value, (_k, v: unknown) =>
    v instanceof Map ? Object.fromEntries(v) : v
  );
  return s.length > 2000 ? `${s.slice(0, 2000)}…` : s;
}

export function expectKind<T extends { kind: string }>(
  value: T,
  kind: T['kind'],
  why?: string
): void {
  if (value.kind !== kind) {
    assert.fail(`${why ? `${why}: ` : ''}expected ${kind}, got ${show(value)}`);
  }
}

/** Narrows too: for a local, not a property that later calls change. */
export function assertKind<T extends { kind: string }, K extends T['kind']>(
  value: T,
  kind: K
): asserts value is Extract<T, { kind: K }> {
  expectKind(value, kind);
}
