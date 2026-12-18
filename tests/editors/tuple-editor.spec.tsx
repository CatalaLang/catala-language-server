import { describe, it, expect, vi } from 'vitest';
import { fireEvent, render, screen, within } from '@testing-library/react';
import { IntlProvider } from 'react-intl';
import type {
  EnumDeclaration,
  RuntimeValue,
  Typ,
} from '../../src/generated/catala_types';
import ValueEditor from '../../src/editors/ValueEditors';
import { RevealContext } from '../../src/editors/reveal';
import { firstUnsetPath } from '../../src/editors/unsetValidation';
import AssertionValueEditor from '../../src/test-case-editor/AssertionValueEditor';
import enMessages from '../../src/locales/en.json';
import {
  arrayVal,
  enumVal,
  expectValueKind,
  intVal,
  ioOf,
  moneyVal,
  renderEditor,
  rv,
  rvWithUid,
  testOf,
  tupleVal,
} from './test-helpers';

const tInt: Typ = { kind: 'TInt' };
const ints: Typ = { kind: 'TArray', value: tInt };
const tuple = (...value: Typ[]): Typ => ({ kind: 'TTuple', value });
const pair = tuple(tInt, { kind: 'TMoney' });
const unset = rv({ kind: 'Unset' });
const optionOf = (payload: Typ): EnumDeclaration => ({
  enum_name: 'Optional',
  constructors: new Map([
    ['Absent', null],
    ['Present', { value: payload }],
  ]),
  ctor_attrs: new Map(),
});

/** The field of a part, by its label. */
function part(label: string): HTMLElement {
  return screen.getByText(label, { selector: 'label' }).parentElement!;
}

function type(field: HTMLElement, text: string): void {
  fireEvent.change(within(field).getByRole('textbox'), {
    target: { value: text },
  });
}

describe('tuple editor', () => {
  it('shows one field per part, numbered as Catala accesses them', () => {
    renderEditor(pair, vi.fn(), {
      value: tupleVal([intVal(3), moneyVal(450)]),
    });
    expect(within(part('1')).getByRole('textbox')).toHaveValue('3');
    expect(within(part('2')).getByRole('textbox')).toHaveValue('4.50');
  });

  it.each<[string, Typ, RuntimeValue, string[]]>([
    ['a variable', pair, tupleVal([intVal(1), moneyVal(1)]), ['p.1', 'p.2']],
    [
      'a tuple in a tuple',
      tuple(tInt, pair),
      tupleVal([intVal(1), tupleVal([intVal(2), moneyVal(3)])]),
      ['p.1', 'p.2', 'p.2.1', 'p.2.2'],
    ],
    [
      'an element of a list',
      { kind: 'TArray', value: pair },
      arrayVal([rvWithUid(tupleVal([intVal(1), moneyVal(1)]).value, 'a')]),
      ['p.1', 'p.2'],
    ],
    [
      'an optional',
      { kind: 'TOption', value: pair },
      enumVal(optionOf(pair), 'Present', tupleVal([intVal(1), moneyVal(1)])),
      ['p.1', 'p.2'],
    ],
  ])('labels the parts of %s like Catala', (_, typ, value, labels) => {
    render(
      <IntlProvider locale="en" messages={enMessages}>
        <ValueEditor
          testIO={ioOf(typ, { value })}
          onValueChange={vi.fn()}
          currentPath={[{ kind: 'StructField', value: 'p' }]}
          diffs={[]}
        />
      </IntlProvider>
    );
    const shown = screen
      .getAllByText(/^p\./, { selector: 'label, .tab' })
      .map((label) => label.textContent);
    expect(shown).toEqual(labels);
  });

  it('edits one part and keeps the rest, attributes included', () => {
    const { onValueChange } = renderEditor(pair, vi.fn(), {
      value: rvWithUid(
        { kind: 'Tuple', value: [intVal(3), moneyVal(450)] },
        'row'
      ),
    });
    type(part('2'), '5');
    expect(onValueChange.mock.lastCall![0].value.value).toEqual(
      rvWithUid({ kind: 'Tuple', value: [intVal(3), moneyVal(500)] }, 'row')
    );
  });

  it.each([
    ['unset', { value: unset }],
    ['missing', undefined],
  ])('fills a tuple part by part when %s', (_, value) => {
    const { onValueChange } = renderEditor(
      tuple(tInt, tInt, ints),
      vi.fn(),
      value
    );
    type(part('2'), '7');
    expectValueKind(onValueChange, 'Tuple', [unset, intVal(7), arrayVal([])]);
  });

  it('edits a tuple inside a tuple', () => {
    const value = tupleVal([intVal(1), tupleVal([intVal(2), moneyVal(300)])]);
    const { onValueChange } = renderEditor(tuple(tInt, pair), vi.fn(), {
      value,
    });
    fireEvent.change(screen.getByDisplayValue('2'), { target: { value: '9' } });
    expectValueKind(onValueChange, 'Tuple', [
      intVal(1),
      tupleVal([intVal(9), moneyVal(300)]),
    ]);
  });

  it('edits a list of tuples', () => {
    const row = (uid: string, n: number): RuntimeValue =>
      rvWithUid({ kind: 'Tuple', value: [intVal(n), moneyVal(100)] }, uid);
    const { onValueChange } = renderEditor(
      { kind: 'TArray', value: pair },
      vi.fn(),
      { value: arrayVal([row('a', 1), row('b', 2)]) }
    );
    fireEvent.change(screen.getByDisplayValue('2'), { target: { value: '8' } });
    expectValueKind(onValueChange, 'Array', [row('a', 1), row('b', 8)]);
  });

  it('shows a difference on its part', () => {
    const value = { value: tupleVal([intVal(3), moneyVal(450)]) };
    render(
      <IntlProvider locale="en" messages={enMessages}>
        <AssertionValueEditor
          testIO={ioOf(pair, value)}
          onValueChange={vi.fn()}
          currentPath={[{ kind: 'StructField', value: 'quote' }]}
          diffs={[
            {
              path: [
                { kind: 'StructField', value: 'quote' },
                { kind: 'TupleIndex', value: 1 },
              ],
              expected: moneyVal(450),
              actual: moneyVal(500),
            },
          ]}
        />
      </IntlProvider>
    );
    expect(part('quote.2')).toHaveTextContent('Actual: 5.00');
    expect(part('quote.1')).not.toHaveTextContent('Actual');
  });

  it('opens the tab of the part holding an unset value', () => {
    const typ = tuple(ints, tuple(ints, ints));
    const value = tupleVal([
      arrayVal([]),
      tupleVal([arrayVal([]), arrayVal([rvWithUid(unset.value, 'hole')])]),
    ]);
    const path = firstUnsetPath(testOf('T', { t: ioOf(typ, { value }) }, {}))!;
    const { container } = render(
      <IntlProvider locale="en" messages={enMessages}>
        <RevealContext.Provider value={{ path, nonce: 1 }}>
          <ValueEditor
            testIO={ioOf(typ, { value })}
            onValueChange={vi.fn()}
            currentPath={[{ kind: 'StructField', value: 't' }]}
            diffs={[]}
          />
        </RevealContext.Provider>
      </IntlProvider>
    );
    expect(container.querySelector('.tab.active')).toHaveTextContent('t.2');
  });
});
