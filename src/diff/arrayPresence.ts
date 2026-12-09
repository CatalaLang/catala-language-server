/* Array presence diff helpers (pure).
 * - Arrays asserted as a whole.
 * - actual-only: present in actual, absent in expected.
 * - expected-only: present in expected, absent in actual.
 * - Append-only accept and delete-last are path-stable; middle ops invalidate.
 */
import type {
  Diff,
  PathSegment,
  RuntimeValue,
} from '../generated/catala_types';
import { isPathPrefix } from './highlight';

function childIndexFromPath(
  parentPath: PathSegment[],
  path: PathSegment[]
): number | null {
  if (!isPathPrefix(parentPath, path)) return null;
  // Only consider direct children (no deeper descendants)
  if (path.length !== parentPath.length + 1) return null;
  const seg = path[parentPath.length];
  return seg?.kind === 'ListIndex' ? seg.value : null;
}

export function findChildIndexDiff(
  diffs: Diff[],
  parentPath: PathSegment[],
  index: number
): Diff | undefined {
  return diffs.find((d) => childIndexFromPath(parentPath, d.path) === index);
}

/** The run's row, for a row only the run has. */
export function actualOnlyRow(d: Diff | undefined): RuntimeValue | undefined {
  return d?.change.kind === 'ActualOnly' ? d.change.value : undefined;
}

export function computeActualOnlyIndices(
  diffs: Diff[],
  parentPath: PathSegment[]
): number[] {
  const res: number[] = [];
  for (const d of diffs) {
    const idx = childIndexFromPath(parentPath, d.path);
    if (idx === null) continue;
    if (d.change.kind === 'ActualOnly') res.push(idx);
  }
  return Array.from(new Set(res)).sort((a, b) => a - b);
}

export function indicesToRender(
  arrayLength: number,
  actualOnlyIndices: number[]
): number[] {
  const base = Array.from({ length: arrayLength }, (_, i) => i);
  return Array.from(new Set([...base, ...actualOnlyIndices])).sort(
    (a, b) => a - b
  );
}

export function canAcceptAppend(arrayLength: number, index: number): boolean {
  return index === arrayLength;
}

export function canRemoveLast(arrayLength: number, index: number): boolean {
  return index === arrayLength - 1;
}
