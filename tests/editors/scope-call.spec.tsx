import { describe, it, expect } from 'vitest';
import { fireEvent, screen } from '@testing-library/react';
import type {
  RuntimeValue,
  ScopeCallDeclaration,
  Typ,
} from '../../src/generated/catala_types';
import { dateVal, renderEditor, rv } from './test-helpers.tsx';

const oneMonth: ScopeCallDeclaration = {
  scope_name: 'Month.OneMonth',
  inputs: new Map([
    ['ref_date', { typ: { kind: 'TDate' }, is_context: false }],
    ['lag', { typ: { kind: 'TInt' }, is_context: true }],
  ]),
};
const typ: Typ = { kind: 'TScopeCall', value: oneMonth };

const call: RuntimeValue = rv({
  kind: 'ScopeCall',
  value: [
    oneMonth,
    new Map([
      ['ref_date', dateVal(2026, 3, 10)],
      ['lag', rv({ kind: 'NotOverridden' })],
    ]),
  ],
});

describe('scope call', () => {
  it('leaves a context variable to its default until overridden', () => {
    const { onValueChange } = renderEditor(typ, undefined, { value: call });
    expect(screen.getByText('result of OneMonth')).toBeTruthy();
    fireEvent.click(screen.getByText('Override'));
    const value = onValueChange.mock.calls.at(-1)?.[0].value?.value.value;
    expect(value?.kind).toBe('ScopeCall');
    expect(value?.value[1].get('lag')?.value.kind).toBe('Unset');
    expect(value?.value[1].get('ref_date')?.value.kind).toBe('Date');
  });
});
