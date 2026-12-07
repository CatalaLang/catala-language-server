import type { ReactElement } from 'react';
import { useIntl } from 'react-intl';
import type {
  PathSegment,
  RuntimeValue,
  ScopeCallDeclaration,
  ScopeInput,
  ValueDef,
} from '../generated/catala_types';
import { createRuntimeValue, getDefaultValue } from './ValueEditors';
import { CompositeEditor } from './CompositeEditor';
import { NestingDepthIncrementer, useNestingDepth } from './NestingDepth';
import { containsUnset } from './unsetValidation';
import { extractSimpleName } from './typeNameUtils';
import { InputField, InputLabel } from './InputField';

const notOverridden = (): RuntimeValue =>
  createRuntimeValue({ kind: 'NotOverridden' });

type ScopeCallEditorProps = {
  declaration: ScopeCallDeclaration;
  valueDef?: ValueDef;
  onValueChange(newValue: RuntimeValue): void;
  editorHook?: (editor: ReactElement, path: PathSegment[]) => ReactElement;
  currentPath: PathSegment[];
  editable?: boolean;
};

export function ScopeCallEditor(props: ScopeCallEditorProps): ReactElement {
  const { declaration, valueDef, onValueChange, currentPath } = props;
  const intl = useIntl();
  const nestingDepth = useNestingDepth();
  const runtimeValue = valueDef?.value;
  const args =
    runtimeValue?.value.kind === 'ScopeCall'
      ? runtimeValue.value.value[1]
      : new Map<string, RuntimeValue>();

  const inputs = Array.from(declaration.inputs.entries());
  // A call not given yet starts from each input's default.
  const argOrDefault = (name: string, input: ScopeInput): RuntimeValue =>
    args.get(name) ??
    (input.is_context ? notOverridden() : getDefaultValue(input.typ));

  function setInput(name: string, value: RuntimeValue): void {
    const next = new Map(
      inputs.map(([n, input]) => [n, argOrDefault(n, input)])
    );
    next.set(name, value);
    onValueChange(
      createRuntimeValue(
        { kind: 'ScopeCall', value: [declaration, next] },
        runtimeValue
      )
    );
  }

  const items = inputs.map(([name, input]) => {
    const value = argOrDefault(name, input);
    return {
      key: name,
      label: <InputLabel name={name} isContext={input.is_context} />,
      type: input.typ,
      hasUnset: containsUnset(value),
      editor: (
        <InputField
          testIo={{ typ: input.typ, value: { value } }}
          isContext={input.is_context}
          path={[...currentPath, { kind: 'StructField', value: name }]}
          readOnly={props.editable === false}
          onTestInputChange={(io) => {
            if (io.value) setInput(name, io.value.value);
          }}
          editorHook={props.editorHook}
        />
      ),
    };
  });

  return (
    <NestingDepthIncrementer>
      <div
        className={`struct-editor struct-container scope-call nest-${nestingDepth % 2}`}
      >
        <div className="scope-call-caption body-b3">
          {intl.formatMessage(
            { id: 'type.scopeCall' },
            { scope: extractSimpleName(declaration.scope_name) }
          )}
        </div>
        <CompositeEditor items={items} currentPath={currentPath} />
      </div>
    </NestingDepthIncrementer>
  );
}
