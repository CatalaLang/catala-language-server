// Editors for a single value type (grouped with a factory function)

import { type ReactElement, useState, useEffect, useRef } from 'react';
import type React from 'react';
import { FormattedMessage, useIntl } from 'react-intl';
import {
  OPTION_ENUM_NAME,
  getOptionCtorLabel,
  isOptionDeclaration,
} from './typeNameUtils';
import type {
  Option,
  TestIo,
  StructDeclaration,
  RuntimeValue,
  RuntimeValueRaw,
  EnumDeclaration,
  Typ,
  ValueDef,
  PathSegment,
  Diff,
} from '../generated/catala_types';
import { ArrayEditor } from './ArrayEditor';
import { ScopeCallEditor } from './ScopeCallEditor';
import { assertUnreachable } from '../shared/util';
import { Combobox } from './Combobox';
import { CompositeEditor } from './CompositeEditor';
import { containsUnset } from './unsetValidation';
import { useNestingDepth, NestingDepthIncrementer } from './NestingDepth';
import { findMatchingDiff } from '../diff/highlight';
import { isAtomicRuntime } from '../diff/diff';
import { confirm } from '../messaging/confirm';
import { Hint } from './Hint';

// Helper to create a RuntimeValue from a RuntimeValueRaw, preserving attrs
export function createRuntimeValue(
  newValueRaw: RuntimeValueRaw,
  originalRuntimeValue?: RuntimeValue
): RuntimeValue {
  return {
    value: newValueRaw,
    attrs: originalRuntimeValue?.attrs ?? [],
  };
}

function makeUnset(originalRuntimeValue?: RuntimeValue): RuntimeValue {
  // Use Unset as a GUI placeholder; server/runtime should treat it as "impossible" value.
  return createRuntimeValue({ kind: 'Unset' }, originalRuntimeValue);
}

function optionEnumDeclaration(payloadType: Typ): EnumDeclaration {
  const constructors = new Map<string, Option<Typ>>();
  constructors.set('Absent', null);
  constructors.set('Present', { value: payloadType });
  return { enum_name: OPTION_ENUM_NAME, constructors, ctor_attrs: new Map() };
}

export function getDefaultValue(
  typ: Typ,
  originalRuntimeValue?: RuntimeValue
): RuntimeValue {
  // Arrays and options have a "sane default": empty list, Absent.
  // All other types start as explicit Unset placeholders.
  switch (typ.kind) {
    case 'TArray':
      return createRuntimeValue(
        { kind: 'Array', value: [] },
        originalRuntimeValue
      );
    case 'TOption':
      return createRuntimeValue(
        {
          kind: 'Enum',
          value: [optionEnumDeclaration(typ.value), ['Absent', null]],
        },
        originalRuntimeValue
      );
    default:
      return makeUnset(originalRuntimeValue);
  }
}

type ValidationState = 'valid' | 'unset' | 'invalid';

/**
 * Returns a CSS validation class and a tooltip title string for the wrapper.
 */
function useValidationHint(state: ValidationState): {
  className: string;
  title: string;
} {
  const intl = useIntl();
  if (state === 'invalid') {
    return {
      className: 'invalid',
      title: intl.formatMessage({
        id: 'editor.invalid',
        defaultMessage: 'Invalid',
      }),
    };
  }
  if (state === 'unset') {
    return {
      className: 'unset',
      title: intl.formatMessage({
        id: 'editor.unset',
        defaultMessage: 'Unset',
      }),
    };
  }
  return { className: '', title: '' };
}

type Props = {
  testIO: TestIo;
  onValueChange(newValue: TestIo): void;
  editorHook?: (editor: ReactElement, path: PathSegment[]) => ReactElement;
  currentPath: PathSegment[];
  diffs: Diff[];
  editable?: boolean;
  onDiffResolved?: (path: PathSegment[]) => void;
  onInvalidateDiffs?: (pathPrefix: PathSegment[]) => void;
};

/*
  Diff policy note:
  - Leaf editors do not auto-accept actual values; acceptance is explicit (e.g., Enum preview button).
  - Arrays handle path-unstable edits (insert/remove/move) in ArrayEditor, asserting arrays as a whole.
*/
export default function ValueEditor(props: Props): ReactElement {
  const {
    testIO,
    onValueChange,
    editorHook = (editor): ReactElement => editor,
    currentPath,
    editable = true,
  } = props;
  const { typ, value: valueDef } = testIO;

  const handleValueChange = (newRuntimeValue: RuntimeValue): void => {
    if (!editable) {
      throw new Error('Attempted to change a read-only value');
    }
    onValueChange({
      typ,
      value: {
        value: newRuntimeValue,
      },
    });
  };

  let editor: ReactElement;

  switch (typ.kind) {
    case 'TInt':
      editor = (
        <IntEditor
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editable={editable}
        />
      );
      break;
    case 'TBool':
      editor = (
        <BoolEditor
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editable={editable}
        />
      );
      break;
    case 'TStruct':
      editor = (
        <StructEditor
          structDeclaration={typ.value}
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editorHook={editorHook}
          currentPath={currentPath}
          diffs={props.diffs}
          editable={editable}
          onDiffResolved={props.onDiffResolved}
          onInvalidateDiffs={props.onInvalidateDiffs}
        />
      );
      break;
    case 'TRat':
      editor = (
        <RatEditor
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editable={editable}
        />
      );
      break;
    case 'TDate':
      editor = (
        <DateEditor
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editable={editable}
        />
      );
      break;
    case 'TDuration':
      editor = (
        <DurationEditor
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editable={editable}
        />
      );
      break;
    case 'TMoney':
      editor = (
        <MoneyEditor
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editable={editable}
        />
      );
      break;
    case 'TEnum':
      editor = (
        <EnumEditor
          enumDeclaration={typ.value}
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editorHook={editorHook}
          currentPath={currentPath}
          diffs={props.diffs}
          editable={editable}
          onDiffResolved={props.onDiffResolved}
          onInvalidateDiffs={props.onInvalidateDiffs}
        />
      );
      break;
    case 'TArray':
      editor = (
        <ArrayEditor
          elementType={typ.value}
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editorHook={editorHook}
          currentPath={currentPath}
          diffs={props.diffs}
          editable={editable}
          onDiffResolved={props.onDiffResolved}
          onInvalidateDiffs={props.onInvalidateDiffs}
        />
      );
      break;
    case 'TOption': {
      editor = (
        <OptionEditor
          enumDeclaration={optionEnumDeclaration(typ.value)}
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editorHook={editorHook}
          currentPath={currentPath}
          diffs={props.diffs}
          editable={editable}
          onDiffResolved={props.onDiffResolved}
          onInvalidateDiffs={props.onInvalidateDiffs}
        />
      );
      break;
    }
    case 'TScopeCall':
      editor = (
        <ScopeCallEditor
          declaration={typ.value}
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editorHook={editorHook}
          currentPath={currentPath}
          editable={editable}
        />
      );
      break;
    case 'TTuple':
      editor = (
        <TupleEditor
          partTypes={typ.value}
          valueDef={valueDef}
          onValueChange={handleValueChange}
          editorHook={editorHook}
          currentPath={currentPath}
          diffs={props.diffs}
          editable={editable}
          onDiffResolved={props.onDiffResolved}
          onInvalidateDiffs={props.onInvalidateDiffs}
        />
      );
      break;
    case 'TArrow':
    case 'TUnit':
    case 'TUnset':
      editor = <i>Unsupported type</i>;
      break;
    default:
      assertUnreachable(typ);
  }

  return editorHook(editor, currentPath);
}

const INT_PATTERN = /^-?\d+$/;

function isValidInt(value: string): boolean {
  return INT_PATTERN.test(value);
}

type IntEditorProps = {
  valueDef?: ValueDef;
  onValueChange(newValue: RuntimeValue): void;
  editable?: boolean;
};

function IntEditor(props: IntEditorProps): ReactElement {
  const runtimeValue = props.valueDef?.value;
  const isUnset = !runtimeValue || runtimeValue.value.kind === 'Unset';
  const initialValue =
    runtimeValue?.value.kind === 'Integer'
      ? runtimeValue.value.value
      : undefined;

  const [displayValue, setDisplayValue] = useState(
    initialValue?.toString() ?? ''
  );
  const [isInvalid, setIsInvalid] = useState(false);
  const vProps = useValidationHint(
    isInvalid ? 'invalid' : isUnset ? 'unset' : 'valid'
  );

  // Update display value if prop changes externally
  useEffect(() => {
    if (isInvalid) return;
    const newValue =
      runtimeValue?.value.kind === 'Integer'
        ? runtimeValue.value.value
        : undefined;
    setDisplayValue(newValue?.toString() ?? '');
  }, [runtimeValue, isInvalid]);

  const handleChange = (event: React.ChangeEvent<HTMLInputElement>): void => {
    const valueStr = event.target.value;
    setDisplayValue(valueStr);

    if (isValidInt(valueStr)) {
      setIsInvalid(false);
      const newValueRaw: RuntimeValueRaw = {
        kind: 'Integer',
        value: Number(valueStr),
      };
      props.onValueChange(createRuntimeValue(newValueRaw, runtimeValue));
    } else if (valueStr.trim() === '') {
      setIsInvalid(false);
      props.onValueChange(makeUnset(runtimeValue));
    } else {
      setIsInvalid(true);
      props.onValueChange(makeUnset(runtimeValue));
    }
  };

  const handleBlur = (): void => {
    if (displayValue.trim() === '') {
      props.onValueChange(makeUnset(runtimeValue));
      setIsInvalid(false);
      return;
    }
    if (!isValidInt(displayValue)) {
      // keep the user's partial invalid input; do not restore previous value
      setIsInvalid(true);
    }
  };

  return (
    <div
      className={`value-editor int-editor-wrapper ${vProps.className}`}
      title={vProps.title}
    >
      <input
        type="text"
        pattern={INT_PATTERN.source}
        value={displayValue}
        onChange={handleChange}
        onBlur={handleBlur}
        className={`int-editor ${displayValue && !isValidInt(displayValue) ? 'invalid' : ''}`}
        disabled={props.editable === false}
      />
    </div>
  );
}

type DateEditorProps = {
  valueDef?: ValueDef;
  onValueChange(newValue: RuntimeValue): void;
  editable?: boolean;
};

function DateEditor(props: DateEditorProps): ReactElement {
  const runtimeValue = props.valueDef?.value;
  const isUnset = !runtimeValue || runtimeValue.value.kind === 'Unset';
  const initialValue =
    runtimeValue?.value.kind === 'Date' ? runtimeValue.value.value : undefined;

  const formatDate = (
    date: { year: number; month: number; day: number } | undefined
  ): string => {
    if (!date) return '';
    return `${String(date.year).padStart(4, '0')}-${String(date.month).padStart(
      2,
      '0'
    )}-${String(date.day).padStart(2, '0')}`;
  };

  const intl = useIntl();
  const [internalValue, setInternalValue] = useState(formatDate(initialValue));
  const [isInvalid, setIsInvalid] = useState(false);
  const vProps = useValidationHint(
    isInvalid ? 'invalid' : isUnset ? 'unset' : 'valid'
  );

  // Update display value if prop changes externally
  useEffect(() => {
    if (isInvalid) return;
    const newValue =
      runtimeValue?.value.kind === 'Date'
        ? runtimeValue.value.value
        : undefined;
    setInternalValue(formatDate(newValue));
  }, [runtimeValue, isInvalid]);

  const parseDate = (
    dateString: string
  ): { year: number; month: number; day: number } | null => {
    const [year, month, day] = dateString.split('-').map(Number);
    if (isNaN(year) || isNaN(month) || isNaN(day)) {
      return null;
    }
    if (year > 9999) {
      //catala date literals are coded on 4 digits
      return null;
    }
    return { year, month, day };
  };

  const handleChange = (event: React.ChangeEvent<HTMLInputElement>): void => {
    const dateStr = event.target.value;
    setInternalValue(dateStr);

    const newDate = parseDate(dateStr);
    if (dateStr.trim() === '') {
      // The browser reports an impossible or partial date as ''.
      setIsInvalid(event.target.validity.badInput);
      props.onValueChange(makeUnset(runtimeValue));
      return;
    }
    commitDate(newDate);
  };

  const commitDate = (date: ReturnType<typeof parseDate>): void => {
    if (date) {
      setIsInvalid(false);
      const newValueRaw: RuntimeValueRaw = { kind: 'Date', value: date };
      props.onValueChange(createRuntimeValue(newValueRaw, runtimeValue));
    } else {
      setIsInvalid(true);
      props.onValueChange(makeUnset(runtimeValue));
    }
  };

  /* The native input copies and pastes one segment (day, month or year) at a
     time; testers copy whole dates between periods. */
  const [copies, setCopies] = useState(0);
  const input = useRef<HTMLInputElement>(null);
  const handleCopy = (event: ClipboardEvent): void => {
    if (internalValue === '' || isInvalid) return;
    event.preventDefault();
    event.clipboardData?.setData('text/plain', internalValue);
    setCopies((n) => n + 1);
  };
  const handlePaste = (event: ClipboardEvent): void => {
    const field = input.current;
    const text = event.clipboardData?.getData('text/plain').trim() ?? '';
    // A lone number cannot go to a segment: the field keeps its value.
    if (field === null || /^\d{1,4}$/.test(text)) return;
    event.preventDefault();
    // The input validates: anything but a real yyyy-mm-dd date empties it.
    field.value = text;
    const valid = field.value !== '';
    setInternalValue(valid ? text : '');
    commitDate(valid ? parseDate(text) : null);
  };
  /* With nothing selected, as in a date input, the copy and paste that VS Code
     replays in the webview go to the document, not to the focused input. */
  useEffect(() => {
    const ifFocused =
      (handle: (event: ClipboardEvent) => void) =>
      (event: ClipboardEvent): void => {
        if (document.activeElement === input.current) handle(event);
      };
    const onCopy = ifFocused(handleCopy);
    const onPaste = ifFocused(handlePaste);
    document.addEventListener('copy', onCopy);
    document.addEventListener('paste', onPaste);
    return (): void => {
      document.removeEventListener('copy', onCopy);
      document.removeEventListener('paste', onPaste);
    };
  });

  const handleBlur = (event: React.FocusEvent<HTMLInputElement>): void => {
    if (internalValue === '') {
      props.onValueChange(makeUnset(runtimeValue));
      // Typing into an empty field fires no change until the date is whole.
      setIsInvalid(event.target.validity.badInput);
    }
  };

  return (
    <div
      className={`value-editor date-editor-wrapper ${vProps.className}`}
      title={
        isInvalid
          ? intl.formatMessage({ id: 'editor.invalidDate' })
          : vProps.title
      }
    >
      <input
        type="date"
        value={internalValue}
        onChange={handleChange}
        onBlur={handleBlur}
        ref={input}
        disabled={props.editable === false}
        max="9999-12-31" /* catala date literals are coded on 4 digits */
      />
      {copies > 0 && (
        <Hint key={copies}>
          <FormattedMessage id="editor.copied" />
        </Hint>
      )}
    </div>
  );
}

const RAT_PATTERN = /^-?\d+(\.\d*)?$/;

function isValidRat(value: string): boolean {
  return RAT_PATTERN.test(value);
}

type RatEditorProps = {
  valueDef?: ValueDef;
  onValueChange(newValue: RuntimeValue): void;
  editable?: boolean;
};

function RatEditor(props: RatEditorProps): ReactElement {
  const runtimeValue = props.valueDef?.value;
  const isUnset = !runtimeValue || runtimeValue.value.kind === 'Unset';
  const initialValue =
    runtimeValue?.value.kind === 'Decimal'
      ? runtimeValue.value.value
      : undefined;

  const [displayValue, setDisplayValue] = useState(
    initialValue?.toString() ?? ''
  );
  const [isInvalid, setIsInvalid] = useState(false);
  const vProps = useValidationHint(
    isInvalid ? 'invalid' : isUnset ? 'unset' : 'valid'
  );

  // Update display value if prop changes externally
  useEffect(() => {
    if (isInvalid) return;
    const newValue =
      runtimeValue?.value.kind === 'Decimal'
        ? runtimeValue.value.value
        : undefined;
    if (parseFloat(displayValue) == newValue) {
      // we're doing an equality check on floats here;
      // but its sole purpose is to preserve user input when
      // inputting a decimal separator, i.e. when
      // the user is typing '13.4' in the process of typing
      // '13.42' ; so the usefulness of this comparison is
      // to keep the user-supplied string to '13.' instead of '13'
      return;
    }
    setDisplayValue(newValue?.toString() ?? '');
  }, [runtimeValue, isInvalid]);

  const handleChange = (event: React.ChangeEvent<HTMLInputElement>): void => {
    const valueStr = event.target.value;
    setDisplayValue(valueStr);

    if (isValidRat(valueStr)) {
      setIsInvalid(false);
      const newValueRaw: RuntimeValueRaw = {
        kind: 'Decimal',
        value: Number(valueStr),
      };
      props.onValueChange(createRuntimeValue(newValueRaw, runtimeValue));
    } else if (valueStr.trim() === '') {
      setIsInvalid(false);
      props.onValueChange(makeUnset(runtimeValue));
    } else {
      setIsInvalid(true);
      props.onValueChange(makeUnset(runtimeValue));
    }
  };

  const handleBlur = (): void => {
    if (displayValue.trim() === '') {
      props.onValueChange(makeUnset(runtimeValue));
      setIsInvalid(false);
      return;
    }
    if (!isValidRat(displayValue)) {
      // keep the user's partial invalid input; do not restore previous value
      setIsInvalid(true);
    }
  };

  return (
    <div
      className={`value-editor rat-editor-wrapper ${vProps.className}`}
      title={vProps.title}
    >
      <input
        type="text"
        pattern={RAT_PATTERN.source}
        value={displayValue}
        onChange={handleChange}
        onBlur={handleBlur}
        className={`rat-editor ${displayValue && !isValidRat(displayValue) ? 'invalid' : ''}`}
        disabled={props.editable === false}
      />
    </div>
  );
}

type BoolEditorProps = {
  valueDef?: ValueDef;
  onValueChange(newValue: RuntimeValue): void;
  editable?: boolean;
};

function BoolEditor(props: BoolEditorProps): ReactElement {
  const runtimeValue = props.valueDef?.value;
  const isUnset = !runtimeValue || runtimeValue.value.kind === 'Unset';
  const vProps = useValidationHint(isUnset ? 'unset' : 'valid');
  const boolValue =
    runtimeValue?.value.kind === 'Bool' ? runtimeValue.value.value : false;

  const handleChange = (event: React.ChangeEvent<HTMLInputElement>): void => {
    // Unset → false → true → false …; no way back to Unset.
    const newVal = isUnset ? false : event.target.checked;
    props.onValueChange(
      createRuntimeValue({ kind: 'Bool', value: newVal }, runtimeValue)
    );
  };

  return (
    <div
      className={`value-editor bool-editor-wrapper ${vProps.className}`}
      title={vProps.title}
    >
      <label className={`bool-toggle${isUnset ? ' bool-toggle--unset' : ''}`}>
        <input
          type="checkbox"
          checked={boolValue}
          onChange={handleChange}
          disabled={props.editable === false}
        />
        <span className="bool-toggle__track" />
        <span className="bool-toggle__label">
          <FormattedMessage
            id={isUnset ? 'editor.unset' : boolValue ? 'true' : 'false'}
          />
        </span>
      </label>
    </div>
  );
}

type DurationEditorProps = {
  valueDef?: ValueDef;
  onValueChange(newValue: RuntimeValue): void;
  editable?: boolean;
};

function DurationEditor(props: DurationEditorProps): ReactElement {
  const runtimeValue = props.valueDef?.value;
  const initialValue =
    runtimeValue?.value.kind === 'Duration'
      ? runtimeValue.value.value
      : undefined;

  const isUnset = !runtimeValue || runtimeValue.value.kind === 'Unset';

  const [years, setYears] = useState<string>(
    initialValue?.years !== undefined ? String(initialValue.years) : ''
  );
  const [months, setMonths] = useState<string>(
    initialValue?.months !== undefined ? String(initialValue.months) : ''
  );
  const [days, setDays] = useState<string>(
    initialValue?.days !== undefined ? String(initialValue.days) : ''
  );
  const [isInvalid, setIsInvalid] = useState(false);
  const vProps = useValidationHint(
    isInvalid ? 'invalid' : isUnset ? 'unset' : 'valid'
  );

  // Update state if prop changes externally
  useEffect(() => {
    if (isInvalid) return;
    const newValue =
      runtimeValue?.value.kind === 'Duration'
        ? runtimeValue.value.value
        : undefined;
    setYears((prev) => {
      if (newValue?.years !== undefined) {
        const v = newValue.years;
        return prev === '' && v === 0 ? '' : String(v);
      }
      return '';
    });
    // Preserve blank inputs for zero values so optional fields remain visually empty
    setMonths((prev) => {
      if (newValue?.months !== undefined) {
        const v = newValue.months;
        return prev === '' && v === 0 ? '' : String(v);
      }
      return '';
    });
    setDays((prev) => {
      if (newValue?.days !== undefined) {
        const v = newValue.days;
        return prev === '' && v === 0 ? '' : String(v);
      }
      return '';
    });
  }, [runtimeValue, isInvalid]);

  const parseIntWithSign = (s: string): number | null => {
    if (s.trim() === '') return null;
    const n = Number(s);
    if (!Number.isInteger(n)) return null;
    return n;
  };

  const SIGNED_INT = /^-?\d*$/;

  const maybeEmitWith = (yStr: string, mStr: string, dStr: string): void => {
    const yEmpty = yStr.trim() === '';
    const mEmpty = mStr.trim() === '';
    const dEmpty = dStr.trim() === '';

    if (yEmpty && mEmpty && dEmpty) {
      props.onValueChange(makeUnset(runtimeValue));
      setIsInvalid(false);
      return;
    }

    const yParsed = yEmpty ? null : parseIntWithSign(yStr);
    const mParsed = mEmpty ? null : parseIntWithSign(mStr);
    const dParsed = dEmpty ? null : parseIntWithSign(dStr);

    const anyInvalid =
      (!yEmpty && yParsed === null) ||
      (!mEmpty && mParsed === null) ||
      (!dEmpty && dParsed === null);

    if (anyInvalid) {
      setIsInvalid(true);
      props.onValueChange(makeUnset(runtimeValue));
      return;
    }

    const newValueRaw: RuntimeValueRaw = {
      kind: 'Duration',
      value: {
        years: yParsed ?? 0,
        months: mParsed ?? 0,
        days: dParsed ?? 0,
      },
    };
    setIsInvalid(false);
    props.onValueChange(createRuntimeValue(newValueRaw, runtimeValue));
  };

  const maybeEmitFromState = (): void => {
    maybeEmitWith(years, months, days);
  };

  const handleBlur = (): void => {
    maybeEmitFromState();
  };

  return (
    <div
      className={`value-editor duration-editor ${vProps.className}`}
      title={vProps.title}
    >
      <div className="duration-fields">
        <label>
          <FormattedMessage id="durationEditor.years" defaultMessage="Years:" />
          <input
            type="text"
            inputMode="numeric"
            pattern="-?[0-9]*"
            value={years}
            onChange={(e) => {
              const v = e.target.value;
              if (!SIGNED_INT.test(v)) return;
              setYears(v);
              maybeEmitWith(v, months, days);
            }}
            onBlur={handleBlur}
            disabled={props.editable === false}
          />
        </label>
        <label>
          <FormattedMessage
            id="durationEditor.months"
            defaultMessage="Months:"
          />
          <input
            type="text"
            inputMode="numeric"
            pattern="-?[0-9]*"
            value={months}
            onChange={(e) => {
              const v = e.target.value;
              if (!SIGNED_INT.test(v)) return;
              setMonths(v);
              maybeEmitWith(years, v, days);
            }}
            onBlur={handleBlur}
            disabled={props.editable === false}
          />
        </label>
        <label>
          <FormattedMessage id="durationEditor.days" defaultMessage="Days:" />
          <input
            type="text"
            inputMode="numeric"
            pattern="-?[0-9]*"
            value={days}
            onChange={(e) => {
              const v = e.target.value;
              if (!SIGNED_INT.test(v)) return;
              setDays(v);
              maybeEmitWith(years, months, v);
            }}
            onBlur={handleBlur}
            disabled={props.editable === false}
          />
        </label>
      </div>
    </div>
  );
}

const MONEY_PATTERN = /^-?\d+(\.\d{0,2})?$/;

function isValidMoney(value: string): boolean {
  return MONEY_PATTERN.test(value);
}

function centsOf(text: string): number {
  return Math.round(parseFloat(text) * 100);
}

function centsToDisplayValue(cents: number | undefined): string {
  return cents === undefined ? '' : (cents / 100).toFixed(2);
}

type MoneyEditorProps = {
  valueDef?: ValueDef;
  onValueChange(newValue: RuntimeValue): void;
  editable?: boolean;
};

function MoneyEditor(props: MoneyEditorProps): ReactElement {
  const runtimeValue = props.valueDef?.value;
  const isUnset = !runtimeValue || runtimeValue.value.kind === 'Unset';
  const initialValue = // in cents
    runtimeValue?.value.kind === 'Money' ? runtimeValue.value.value : undefined;

  const [displayValue, setDisplayValue] = useState(
    centsToDisplayValue(initialValue)
  );
  const [isInvalid, setIsInvalid] = useState(false);
  const intl = useIntl();
  const vProps = useValidationHint(
    isInvalid ? 'invalid' : isUnset ? 'unset' : 'valid'
  );

  // Update display value if prop changes externally
  useEffect(() => {
    if (isInvalid) return;
    const newValue =
      runtimeValue?.value.kind === 'Money'
        ? runtimeValue.value.value
        : undefined;
    // The text the user is typing may already denote the incoming amount
    // ('12.' or '12.0' for 1200): reformatting it would eat their keystrokes.
    if (isValidMoney(displayValue) && centsOf(displayValue) === newValue)
      return;
    setDisplayValue(centsToDisplayValue(newValue));
  }, [runtimeValue, isInvalid]);

  const handleChange = (event: React.ChangeEvent<HTMLInputElement>): void => {
    const valueStr = event.target.value;
    setDisplayValue(valueStr);

    if (isValidMoney(valueStr)) {
      setIsInvalid(false);
      const newValueRaw: RuntimeValueRaw = {
        kind: 'Money',
        value: centsOf(valueStr),
      };
      props.onValueChange(createRuntimeValue(newValueRaw, runtimeValue));
    } else if (valueStr.trim() === '') {
      setIsInvalid(false);
      props.onValueChange(makeUnset(runtimeValue));
    } else {
      setIsInvalid(true);
      props.onValueChange(makeUnset(runtimeValue));
    }
  };

  const handleBlur = (): void => {
    if (displayValue.trim() === '') {
      props.onValueChange(makeUnset(runtimeValue));
      setIsInvalid(false);
      return;
    }
    if (isValidMoney(displayValue)) {
      setDisplayValue(centsToDisplayValue(centsOf(displayValue)));
    }
  };

  // Determine currency style based on locale
  const locale = intl.locale;
  const currencyClass = locale.startsWith('fr')
    ? 'currency-eur'
    : 'currency-usd';

  return (
    <div
      className={`value-editor money-editor ${currencyClass} ${vProps.className}`}
      title={vProps.title}
    >
      <input
        type="text"
        pattern={MONEY_PATTERN.source}
        value={displayValue}
        onChange={handleChange}
        onBlur={handleBlur}
        className={displayValue && !isValidMoney(displayValue) ? 'invalid' : ''}
        disabled={props.editable === false}
      />
    </div>
  );
}

type StructEditorProps = {
  structDeclaration: StructDeclaration;
  fieldSegment?: (fieldName: string) => PathSegment;
  fieldLabel?: (fieldName: string) => string;
  valueDef?: ValueDef;
  onValueChange(newValue: RuntimeValue): void;
  editorHook?: (editor: ReactElement, path: PathSegment[]) => ReactElement;
  currentPath: PathSegment[];
  diffs: Diff[];
  editable?: boolean;
  onDiffResolved?: (path: PathSegment[]) => void;
  onInvalidateDiffs?: (pathPrefix: PathSegment[]) => void;
};

function StructEditor(props: StructEditorProps): ReactElement {
  const {
    structDeclaration,
    fieldSegment = (value): PathSegment => ({ kind: 'StructField', value }),
    fieldLabel = (name): string => name,
    valueDef,
    onValueChange,
    editorHook,
    currentPath,
    editable,
  } = props;
  const runtimeValue = valueDef?.value;
  const fields = structDeclaration.fields;
  const currentStructData =
    runtimeValue?.value.kind === 'Struct'
      ? runtimeValue.value.value
      : undefined;
  const currentMap = currentStructData?.[1] ?? new Map<string, RuntimeValue>();

  const handleFieldChange = (
    fieldName: string,
    fieldRuntimeValue: RuntimeValue // Note: This is the full RuntimeValue for the field
  ): void => {
    const isStructPresent = runtimeValue?.value.kind === 'Struct';
    const newMap = new Map(currentMap);

    // If the struct did not exist yet, pre-fill all fields with Unset placeholders
    if (!isStructPresent) {
      for (const [fname, ftype] of fields.entries()) {
        if (!newMap.has(fname)) {
          newMap.set(fname, getDefaultValue(ftype));
        }
      }
    }

    // Set/overwrite the edited field
    newMap.set(fieldName, fieldRuntimeValue);

    const newValueRaw: RuntimeValueRaw = {
      kind: 'Struct',
      value: [structDeclaration, newMap],
    };
    onValueChange(createRuntimeValue(newValueRaw, runtimeValue));
  };

  // Create editor items for CompositeEditor
  const editorItems = Array.from(fields.entries()).map(
    ([fieldName, fieldType]) => {
      const segment = fieldSegment(fieldName);
      const childPath = [...currentPath, segment];
      const fieldValue = currentMap.get(fieldName);
      const rawFieldValue = fieldValue?.value;
      const count =
        fieldType.kind === 'TArray' && rawFieldValue?.kind === 'Array'
          ? rawFieldValue.value.length
          : undefined;

      return {
        key: fieldName,
        segment,
        label: fieldLabel(fieldName),
        type: fieldType,
        count,
        hasUnset: fieldValue !== undefined && containsUnset(fieldValue),
        editor: (
          <ValueEditor
            testIO={{
              typ: fieldType,
              value: fieldValue ? { value: fieldValue } : undefined,
            }}
            onValueChange={(newFieldTestIo) => {
              if (newFieldTestIo.value) {
                handleFieldChange(fieldName, newFieldTestIo.value.value);
              }
            }}
            editorHook={editorHook}
            currentPath={childPath}
            diffs={props.diffs}
            editable={editable}
            onDiffResolved={props.onDiffResolved}
            onInvalidateDiffs={props.onInvalidateDiffs}
          />
        ),
      };
    }
  );

  const nestingDepth = useNestingDepth();

  return (
    <NestingDepthIncrementer>
      <div
        className={`struct-editor struct-container nest-${nestingDepth % 2}`}
      >
        <CompositeEditor items={editorItems} currentPath={currentPath} />
      </div>
    </NestingDepthIncrementer>
  );
}

type TupleEditorProps = Omit<
  StructEditorProps,
  'structDeclaration' | 'fieldSegment' | 'fieldLabel'
> & { partTypes: Typ[] };

/** Catala-like name of the tuple at [path], e.g. `p.2`; list rows and enum
 *  payloads add nothing (`l.1` for parts of a list `l` of pairs). */
function tupleName(path: PathSegment[]): string | undefined {
  let name: string | undefined;
  for (const segment of path) {
    if (segment.kind === 'StructField') name = segment.value;
    else if (segment.kind === 'TupleIndex' && name !== undefined)
      name += `.${segment.value + 1}`;
  }
  return name;
}

/** A tuple is edited as a structure whose fields are 1, 2, ..., the names
 *  Catala accesses its parts by. */
function TupleEditor(props: TupleEditorProps): ReactElement {
  const { partTypes, valueDef, onValueChange, ...rest } = props;
  const tuple = valueDef?.value;
  const name = tupleName(props.currentPath);
  const byName = <T,>(parts: T[]): Map<string, T> =>
    new Map(parts.map((part, i) => [String(i + 1), part]));
  const declaration = { struct_name: '', fields: byName(partTypes) };

  return (
    <StructEditor
      {...rest}
      structDeclaration={declaration}
      fieldSegment={(index) => ({
        kind: 'TupleIndex',
        value: Number(index) - 1,
      })}
      fieldLabel={(index) => (name === undefined ? index : `${name}.${index}`)}
      valueDef={
        tuple?.value.kind === 'Tuple'
          ? {
              value: createRuntimeValue(
                {
                  kind: 'Struct',
                  value: [declaration, byName(tuple.value.value)],
                },
                tuple
              ),
            }
          : undefined
      }
      onValueChange={({ value }) => {
        if (value.kind !== 'Struct') return;
        const parts = Array.from(value.value[1].values());
        onValueChange(
          createRuntimeValue({ kind: 'Tuple', value: parts }, tuple)
        );
      }}
    />
  );
}

type EnumEditorProps = {
  enumDeclaration: EnumDeclaration;
  valueDef?: ValueDef;
  onValueChange(newValue: RuntimeValue): void;
  editorHook?: (editor: ReactElement, path: PathSegment[]) => ReactElement;
  currentPath: PathSegment[];
  diffs: Diff[];
  editable?: boolean;
  onDiffResolved?: (path: PathSegment[]) => void;
  onInvalidateDiffs?: (pathPrefix: PathSegment[]) => void;
};

function needsEnumActualPreview(diff: Diff | undefined): diff is Diff {
  if (diff?.actual.value.kind !== 'Enum' || diff.expected.value.kind !== 'Enum')
    return false;
  const [, [labelA, payloadA]] = diff.actual.value.value;
  const [, [labelE]] = diff.expected.value.value;
  const payloadActualRv = payloadA?.value;
  return (
    labelA !== labelE && !!payloadActualRv && !isAtomicRuntime(payloadActualRv)
  );
}

function EnumEditor(props: EnumEditorProps): ReactElement {
  const {
    enumDeclaration,
    valueDef,
    onValueChange,
    editorHook,
    currentPath,
    editable,
  } = props;
  const runtimeValue = valueDef?.value;
  const currentEnumData =
    runtimeValue?.value.kind === 'Enum' ? runtimeValue.value.value : undefined;

  const isUnset = !runtimeValue || runtimeValue.value.kind === 'Unset';
  const vProps = useValidationHint(isUnset ? 'unset' : 'valid');
  const currentCtor = currentEnumData ? currentEnumData[1][0] : null;
  const currentPayload = currentEnumData ? currentEnumData[1][1] : null;
  const currentCtorType =
    currentCtor !== null
      ? enumDeclaration.constructors.get(currentCtor)
      : undefined; // Option<Typ> | undefined

  // If there is a diff exactly at this enum node and the enum labels differ,
  // and the actual payload is non-atomic (complex), render an actual preview
  // (read-only), similar to arrays' phantom view.
  const enumTyp: Typ = { kind: 'TEnum', value: enumDeclaration };
  const matchingDiff = findMatchingDiff(props.diffs, currentPath);
  const showEnumActualPreview = needsEnumActualPreview(matchingDiff);

  // Note: do not early-return here; we render the expected editor and, when applicable,
  // an "actual preview" block alongside it further below.
  const intl = useIntl();
  const isOption = isOptionDeclaration(enumDeclaration);
  const ctorOptions = Array.from(enumDeclaration.constructors.keys()).map(
    (name) => {
      const labelAttr = enumDeclaration.ctor_attrs
        .get(name)
        ?.find((a) => a.kind === 'Description');
      return {
        value: name,
        label: isOption ? getOptionCtorLabel(name, intl) : name,
        description: labelAttr?.value,
      };
    }
  );

  const handleCtorChange = (selected: string | null): void => {
    if (editable === false) return;
    if (selected === null) {
      onValueChange(makeUnset(runtimeValue));
      return;
    }
    const newCtor = selected;
    const newCtorType = enumDeclaration.constructors.get(newCtor);

    let newPayload: Option<RuntimeValue> = null;
    if (newCtorType?.value) {
      // Initialize payload with default for its type (empty array for arrays, Unset otherwise)
      newPayload = { value: getDefaultValue(newCtorType.value) };
    }

    const newValueRaw: RuntimeValueRaw = {
      kind: 'Enum',
      value: [enumDeclaration, [newCtor, newPayload]],
    };
    onValueChange(createRuntimeValue(newValueRaw, runtimeValue));
  };

  const handlePayloadChange = (newPayloadTestIo: TestIo): void => {
    // newPayloadTestIo contains the updated ValueDef for the payload
    const newPayloadValue = newPayloadTestIo.value?.value ?? null; // Extract RuntimeValue or null

    // Construct the Option<RuntimeValue> correctly
    const newPayloadOption: Option<RuntimeValue> =
      newPayloadValue === null ? null : { value: newPayloadValue };

    const newValueRaw: RuntimeValueRaw = {
      kind: 'Enum',
      value: [enumDeclaration, [currentCtor!, newPayloadOption]],
    };
    onValueChange(createRuntimeValue(newValueRaw, runtimeValue));
  };

  // Build the expected editor (existing UI)
  const expectedEditor = (
    <div
      className={`value-editor enum-editor ${vProps.className}`}
      title={vProps.title}
    >
      <Combobox
        options={ctorOptions}
        value={currentCtor}
        onChange={handleCtorChange}
        disabled={editable === false}
      />
      {/* Render payload editor only if the current constructor expects one */}
      {currentCtor !== null && currentCtorType?.value && (
        <div className="enum-payload-editor">
          <ValueEditor
            testIO={{
              typ: currentCtorType.value,
              value: currentPayload?.value
                ? { value: currentPayload.value } // Create temporary ValueDef for payload
                : undefined,
            }}
            onValueChange={handlePayloadChange}
            editorHook={editorHook}
            // Server diff paths name the payload; each node's path is its own.
            currentPath={[
              ...currentPath,
              { kind: 'EnumPayload', value: currentCtor },
            ]}
            diffs={props.diffs}
            editable={editable}
            onDiffResolved={props.onDiffResolved}
            onInvalidateDiffs={props.onInvalidateDiffs}
          />
        </div>
      )}
    </div>
  );

  if (showEnumActualPreview) {
    return (
      <div className="diff-highlight container-diff enum-preview enum-phantom">
        <div className="expected-value">
          <div className="expected-label">
            <FormattedMessage id="diff.expected" defaultMessage="Expected" />
          </div>
          {expectedEditor}
        </div>
        <div className="actual-preview-value phantom-actual-value">
          <div className="actual-preview-label phantom-actual-label">
            <FormattedMessage
              id="diff.actualValue"
              defaultMessage="Actual value"
            />
          </div>
          <div className="actual-preview-content phantom-actual-content">
            <ValueEditor
              testIO={{ typ: enumTyp, value: { value: matchingDiff.actual } }}
              onValueChange={() => {
                // read-only preview
              }}
              editorHook={undefined}
              currentPath={currentPath}
              diffs={[]}
              editable={false}
            />
          </div>
          <button
            className="diff-action-accept array-phantom-action array-phantom-add"
            onClick={() => {
              if (editable === false) return;
              onValueChange(
                createRuntimeValue(matchingDiff.actual.value, runtimeValue)
              );
              props.onDiffResolved?.(currentPath);
            }}
            disabled={editable === false}
          >
            <span className="codicon codicon-check"></span>
            <FormattedMessage
              id="diff.replaceExpected"
              defaultMessage="Replace expected with computed value"
            />
          </button>
        </div>
      </div>
    );
  }

  // Fallback: just the expected editor
  return expectedEditor;
}

// A single value is quick to retype; a filled struct or list is not.
function needsClearConfirm(rv: RuntimeValue): boolean {
  const v = rv.value;
  switch (v.kind) {
    case 'Array':
      return v.value.length > 0;
    case 'Tuple':
      return v.value.some((part) => part.value.kind !== 'Unset');
    case 'Struct':
      return Array.from(v.value[1].values()).some(
        (field) => field.value.kind !== 'Unset'
      );
    case 'Enum': {
      const payload = v.value[1][1];
      return !!payload && needsClearConfirm(payload.value);
    }
    default:
      return false;
  }
}

/** One line per optional: an "Absent +" chip, or the payload editor with a
 *  × back to Absent. */
function OptionEditor(props: EnumEditorProps): ReactElement {
  const { enumDeclaration, valueDef, onValueChange, currentPath, editable } =
    props;
  const intl = useIntl();
  // Set on "Absent +": focus the payload once it has rendered.
  const focusPayload = useRef(false);

  const runtimeValue = valueDef?.value;
  const enumData =
    runtimeValue?.value.kind === 'Enum' ? runtimeValue.value.value[1] : null;
  const payloadType = enumDeclaration.constructors.get('Present')!.value;
  // Kept as a dropdown: unset options, the expected/actual preview, and directly
  // nested options (compact at every level, Absent and Present(Absent) would
  // look the same).
  if (
    !enumData ||
    payloadType.kind === 'TOption' ||
    needsEnumActualPreview(findMatchingDiff(props.diffs, currentPath))
  ) {
    return <EnumEditor {...props} />;
  }
  const [ctor, payload] = enumData;
  const absentLabel = getOptionCtorLabel('Absent', intl);

  const setCtor = (newCtor: string, newPayload: Option<RuntimeValue>): void =>
    onValueChange(
      createRuntimeValue(
        { kind: 'Enum', value: [enumDeclaration, [newCtor, newPayload]] },
        runtimeValue
      )
    );

  if (ctor === 'Absent' && editable === false) {
    return <span className="option-absent">{absentLabel}</span>;
  }

  const setPresent = (): void => {
    focusPayload.current = true;
    setCtor('Present', { value: getDefaultValue(payloadType) });
  };

  const clear = async (): Promise<void> => {
    if (
      payload &&
      needsClearConfirm(payload.value) &&
      !(await confirm('ClearOptional'))
    )
      return;
    setCtor('Absent', null);
  };

  const toggleLabel = intl.formatMessage({
    id: ctor === 'Absent' ? 'option.setValue' : 'option.clear',
  });

  // The toggle stays the same element in both states, so it keeps the focus.
  return (
    <div
      className="option-editor"
      ref={(div) => {
        if (div && focusPayload.current) {
          focusPayload.current = false;
          div.querySelector<HTMLElement>('input, select, button')?.focus();
        }
      }}
    >
      {ctor === 'Absent' ? (
        <span
          className="option-absent option-absent-field"
          onClick={setPresent}
        >
          {absentLabel}
        </span>
      ) : (
        <ValueEditor
          testIO={{ typ: payloadType, value: payload ?? undefined }}
          onValueChange={(newPayload) =>
            setCtor(
              ctor,
              newPayload.value ? { value: newPayload.value.value } : null
            )
          }
          editorHook={props.editorHook}
          currentPath={[...currentPath, { kind: 'EnumPayload', value: ctor }]}
          diffs={props.diffs}
          editable={editable}
          onDiffResolved={props.onDiffResolved}
          onInvalidateDiffs={props.onInvalidateDiffs}
        />
      )}
      {editable !== false && (
        <button
          className="option-toggle-btn"
          title={toggleLabel}
          aria-label={toggleLabel}
          onClick={() => (ctor === 'Absent' ? setPresent() : void clear())}
        >
          <span
            className={`codicon codicon-${ctor === 'Absent' ? 'add' : 'close'}`}
          ></span>
        </button>
      )}
    </div>
  );
}
