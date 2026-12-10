import { type ReactElement, useState } from 'react';
import { useIntl } from 'react-intl';
import type { PathSegment, TestIo } from '../generated/catala_types';
import ValueEditor, {
  createRuntimeValue,
  getDefaultValue,
} from './ValueEditors';
import { confirm } from '../messaging/confirm';
import { Identifier } from './Identifier';

type InputFieldProps = {
  testIo: TestIo;
  isContext: boolean;
  /** A test's input, or an input of a call in it. */
  path: PathSegment[];
  readOnly?: boolean;
  onTestInputChange(newValue: TestIo): void;
  editorHook?: (editor: ReactElement, path: PathSegment[]) => ReactElement;
};

export function InputField({
  testIo,
  isContext,
  path,
  readOnly,
  onTestInputChange,
  editorHook,
}: InputFieldProps): ReactElement {
  const intl = useIntl();
  // false iff the context var is NotOverridden (using scope-computed default)
  const [overriding, setOverriding] = useState(
    () => testIo.value?.value.value.kind !== 'NotOverridden'
  );

  function startOverride(): void {
    setOverriding(true);
    onTestInputChange({
      ...testIo,
      value: { value: getDefaultValue(testIo.typ), pos: undefined },
    });
  }

  async function resetToDefault(): Promise<void> {
    const hasData = testIo.value?.value.value.kind !== 'NotOverridden';
    if (hasData) {
      const confirmed = await confirm('ResetContextVar');
      if (!confirmed) return;
    }
    setOverriding(false);
    onTestInputChange({
      ...testIo,
      value: {
        value: createRuntimeValue({ kind: 'NotOverridden' }),
        pos: undefined,
      },
    });
  }

  if (!overriding) {
    return (
      <div className="context-var-placeholder">
        <span className="context-var-default-text">
          {intl.formatMessage({ id: 'testEditor.usingComputedDefault' })}
        </span>
        {!readOnly && (
          <button className="button-action-dvp body-b3" onClick={startOverride}>
            {intl.formatMessage({ id: 'testEditor.override' })}
          </button>
        )}
      </div>
    );
  }

  return (
    <div className={isContext ? 'context-var-editor' : undefined}>
      <ValueEditor
        testIO={testIo}
        onValueChange={onTestInputChange}
        editable={!readOnly}
        editorHook={editorHook}
        currentPath={path}
        diffs={[]}
      />
      {isContext && !readOnly && (
        <button
          className="context-var-reset-btn"
          onClick={resetToDefault}
          title={intl.formatMessage({ id: 'testEditor.resetToDefault' })}
        >
          <span className="codicon codicon-trash"></span>
        </button>
      )}
    </div>
  );
}

export function InputLabel({
  name,
  isContext,
}: {
  name: string;
  isContext: boolean;
}): ReactElement {
  const intl = useIntl();
  if (!isContext) return <Identifier name={name} />;
  return (
    <span className="context-var-label">
      <span
        className="context-var-badge"
        title={intl.formatMessage({ id: 'testEditor.contextVarTitle' })}
        aria-hidden="true"
      >
        C
      </span>
      <Identifier name={name} />
    </span>
  );
}
