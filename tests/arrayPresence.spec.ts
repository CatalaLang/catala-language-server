import { describe, it, expect } from 'vitest';
import type {
  Diff,
  PathSegment,
  TestValue,
} from '../src/generated/catala_types';
import {
  computeActualOnlyIndices,
  indicesToRender,
  canAcceptAppend,
  canRemoveLast,
  findChildIndexDiff,
} from '../src/diff/arrayPresence';

function rvInt(n: number): TestValue {
  return { value: { kind: 'Integer', value: n }, attrs: [] };
}
function childPath(parent: PathSegment[], idx: number): PathSegment[] {
  return [...parent, { kind: 'ListIndex', value: idx }];
}

describe('array presence helpers', () => {
  const parent: PathSegment[] = [{ kind: 'StructField', value: 'out' }];

  it('computes phantom add indices for 0 expected / 2 actual', () => {
    const diffs: Diff[] = [
      {
        path: childPath(parent, 0),
        change: { kind: 'ActualOnly', value: rvInt(10) },
      },
      {
        path: childPath(parent, 1),
        change: { kind: 'ActualOnly', value: rvInt(20) },
      },
    ];
    expect(computeActualOnlyIndices(diffs, parent)).toEqual([0, 1]);
  });

  it('unions base indices and phantoms', () => {
    expect(indicesToRender(0, [0, 1])).toEqual([0, 1]);
    expect(indicesToRender(1, [1])).toEqual([0, 1]);
  });

  it('append-only accept rule', () => {
    expect(canAcceptAppend(0, 0)).toBe(true);
    expect(canAcceptAppend(1, 1)).toBe(true);
    expect(canAcceptAppend(1, 0)).toBe(false);
  });

  it('delete-last only rule', () => {
    expect(canRemoveLast(1, 0)).toBe(true);
    expect(canRemoveLast(2, 1)).toBe(true);
    expect(canRemoveLast(2, 0)).toBe(false);
  });

  it('finds diff at child index', () => {
    const d: Diff = {
      path: childPath(parent, 3),
      change: { kind: 'ActualOnly', value: rvInt(1) },
    };
    expect(findChildIndexDiff([d], parent, 3)).toBe(d);
    expect(findChildIndexDiff([d], parent, 2)).toBeUndefined();
  });

  it('ignores nested descendant diffs for this parent', () => {
    const nestedPath = [
      ...childPath(parent, 0),
      { kind: 'ListIndex', value: 2 } as const,
    ];
    const d: Diff = {
      path: nestedPath as unknown as PathSegment[],
      change: { kind: 'ActualOnly', value: rvInt(1) },
    };
    expect(computeActualOnlyIndices([d], parent)).toEqual([]);
  });
});
