import { type ReactElement } from 'react';
import { FormattedMessage, useIntl } from 'react-intl';
import type {
  EnumDeclaration,
  TestIo,
  Diff,
  DiffChange,
  PathSegment,
  RuntimeValue,
} from '../generated/catala_types';
import ValueEditor from '../editors/ValueEditors';
import { renderAtomicValue } from './testCaseUtils';
import {
  getOptionCtorLabel,
  isOptionDeclaration,
} from '../editors/typeNameUtils';
import '../styles/assertions-editor.css';
import { findMatchingDiff, isParentOfAnyDiff } from '../diff/highlight';
import { isAtomicRuntime } from '../diff/diff';

// Diff policy note: this component only renders highlights. Path-stable accept actions should call onDiffResolved(path).
// Array structural edits are path-unstable and handled in ArrayEditor via onInvalidateDiffs; arrays are asserted as a whole.
type Props = {
  testIO: TestIo;
  onValueChange: (newValue: TestIo) => void;
  diffs?: Diff[];
  currentPath: PathSegment[];
  highlightDiffs?: boolean;
  editable?: boolean;
  onDiffResolved?: (path: PathSegment[]) => void;
  onInvalidateDiffs?: (pathPrefix: PathSegment[]) => void;
  /** Applied outside the diff highlight, for marks that are not diffs. */
  editorHook?: (editor: ReactElement, path: PathSegment[]) => ReactElement;
};

function actualSide(change: DiffChange): RuntimeValue | undefined {
  switch (change.kind) {
    case 'Changed':
      return change.value.actual;
    case 'ExpectedOnly':
      return undefined;
    case 'ActualOnly':
      return change.value;
  }
}

/**
 * Creates a hook function that highlights editors with diffs
 */
function createDiffHighlightHook(
  diffs: Diff[],
  formatBool: (b: boolean) => string,
  formatCtor: (decl: EnumDeclaration, name: string) => string
) {
  return (editor: ReactElement, path: PathSegment[]): ReactElement => {
    // Check if current path matches any diff path (exact match)
    const matchingDiff = findMatchingDiff(diffs, path);

    // Special-case: for enums where expected is a simple label (no payload)
    // and actual has a complex payload, let the EnumEditor render an actual
    // preview (read-only) instead of the atomic banner here.

    const change =
      matchingDiff?.change.kind === 'Changed'
        ? matchingDiff.change.value
        : null;
    if (
      change?.actual.value.kind === 'Enum' &&
      change.expected.value.kind === 'Enum'
    ) {
      const [, [, payload]] = change.actual.value.value;
      const actualPayload = payload?.value;
      const expectedIsSimple = change.expected.value.value[1][1] === null;
      const actualPayloadIsComplex =
        !!actualPayload && !isAtomicRuntime(actualPayload);
      if (expectedIsSimple && actualPayloadIsComplex) {
        // Defer to EnumEditor preview UI
        return editor;
      }
    }

    // Check if this is a parent of a diff path (for containers)
    const isParentOfDiff = !matchingDiff && isParentOfAnyDiff(diffs, path);

    if (matchingDiff) {
      // For regular atomic values, show expected vs actual
      return (
        <div className="diff-highlight atomic-diff">
          {editor}
          <div className="diff-actual">
            <FormattedMessage id="diff.actual" />:{' '}
            {renderAtomicValue(
              actualSide(matchingDiff.change),
              formatBool,
              formatCtor
            )}
          </div>
        </div>
      );
    } else if (isParentOfDiff) {
      // For containers that have diffs somewhere inside them
      return <div className="diff-highlight container-diff">{editor}</div>;
    }

    return editor;
  };
}

export default function AssertionValueEditor(props: Props): ReactElement {
  const {
    testIO,
    onValueChange,
    diffs = [],
    currentPath,
    highlightDiffs = true,
    editable,
    onDiffResolved,
    onInvalidateDiffs,
  } = props;
  const intl = useIntl();
  const formatBool = (b: boolean): string =>
    intl.formatMessage({ id: b ? 'true' : 'false' });
  const formatCtor = (decl: EnumDeclaration, name: string): string =>
    isOptionDeclaration(decl) ? getOptionCtorLabel(name, intl) : name;

  // Array item phantom rendering is handled inside ArrayEditor based on diffs.

  // Create the diff highlight hook if we have diffs
  const diffHook =
    diffs.length > 0 && highlightDiffs
      ? createDiffHighlightHook(diffs, formatBool, formatCtor)
      : undefined;
  const outerHook = props.editorHook;
  const editorHook =
    outerHook === undefined
      ? diffHook
      : (editor: ReactElement, path: PathSegment[]): ReactElement =>
          outerHook(diffHook ? diffHook(editor, path) : editor, path);

  return (
    <div className="assertion-value-editor">
      <ValueEditor
        testIO={testIO}
        onValueChange={onValueChange}
        editable={editable}
        editorHook={editorHook}
        currentPath={currentPath}
        diffs={diffs}
        onDiffResolved={onDiffResolved}
        onInvalidateDiffs={onInvalidateDiffs}
      />
    </div>
  );
}
