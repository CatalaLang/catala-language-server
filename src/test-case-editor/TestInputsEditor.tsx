import type { ReactElement, ReactNode } from 'react';
import type {
  PathSegment,
  TestInputs,
  TestIo,
  ScopeDef,
} from '../generated/catala_types';
import { CompositeEditor, type EditorItem } from '../editors/CompositeEditor';
import { containsUnset } from '../editors/unsetValidation';
import { InputField, InputLabel } from '../editors/InputField';

type Props = {
  test_inputs: TestInputs;
  tested_scope: ScopeDef;
  onTestInputsChange(newValue: TestInputs): void;
  readOnly?: boolean;
  /** Rendered next to an input's name (the recovery view's carry marks). */
  labelExtra?: (inputName: string) => ReactNode;
  /** Decorates any nested editor by path, as the diff highlighter does. */
  editorHook?: (editor: ReactElement, path: PathSegment[]) => ReactElement;
  /** See CompositeEditor. */
  orderKeys?: string[];
};

export default function TestInputsEditor(props: Props): ReactElement {
  const editorItems: EditorItem[] = Array.from(props.test_inputs.entries()).map(
    ([inputName, testIo]) => {
      const isContext =
        props.tested_scope.inputs.get(inputName)?.is_context ?? false;

      function onTestInputChange(newValue: TestIo): void {
        props.onTestInputsChange(
          new Map([...props.test_inputs, [inputName, newValue]])
        );
      }

      const label = <InputLabel name={inputName} isContext={isContext} />;

      const rawValue = testIo.value?.value.value;
      const count =
        testIo.typ.kind === 'TArray' && rawValue?.kind === 'Array'
          ? rawValue.value.length
          : undefined;

      return {
        key: inputName,
        label,
        mark: props.labelExtra?.(inputName),
        type: testIo.typ,
        count,
        hasUnset:
          !props.readOnly &&
          testIo.value !== undefined &&
          containsUnset(testIo.value.value),
        editor: (
          <InputField
            testIo={testIo}
            path={[{ kind: 'StructField', value: inputName }]}
            isContext={isContext}
            readOnly={props.readOnly}
            onTestInputChange={onTestInputChange}
            editorHook={props.editorHook}
          />
        ),
      };
    }
  );

  return (
    <div className="test-inputs data-card">
      <CompositeEditor
        items={editorItems}
        atomicElements={true}
        currentPath={[]}
        orderKeys={props.orderKeys}
      />
    </div>
  );
}
