import { describe, it, expect } from 'vitest';
import { render, within } from '@testing-library/react';
import { IntlProvider } from 'react-intl';
import { TableArrayEditor } from '../../src/editors/TableArrayEditor';
import {
  columnGroups,
  headerRows as rows,
  tryCreateTableSchema,
} from '../../src/editors/tableArrayUtils';
import enMessages from '../../src/locales/en.json';
import type { StructDeclaration, Typ } from '../../src/generated/catala_types';

// Housing { code: int, occupation: Period, considered: Period, rent: int, lease: Period }
const period: StructDeclaration = {
  struct_name: 'Period',
  fields: new Map<string, Typ>([
    ['start', { kind: 'TDate' }],
    ['end', { kind: 'TDate' }],
  ]),
};
const housing: StructDeclaration = {
  struct_name: 'Housing',
  fields: new Map<string, Typ>([
    ['code', { kind: 'TInt' }],
    ['occupation', { kind: 'TStruct', value: period }],
    ['considered', { kind: 'TStruct', value: period }],
    ['rent', { kind: 'TInt' }],
    ['lease', { kind: 'TStruct', value: period }],
  ]),
};
const housingType: Typ = { kind: 'TStruct', value: housing };

function renderTable(): HTMLElement {
  const schema = tryCreateTableSchema(housingType);
  if (!schema.ok) throw new Error('expected a table schema');
  const { container } = render(
    <IntlProvider locale="en" messages={enMessages}>
      <TableArrayEditor
        elementType={housingType}
        schema={schema.schema}
        valueDef={{
          value: {
            value: {
              kind: 'Array',
              value: [
                {
                  value: { kind: 'Struct', value: [housing, new Map()] },
                  attrs: [],
                },
              ],
            },
            attrs: [],
          },
        }}
        onValueChange={() => {}}
        currentPath={[]}
        diffs={[]}
      />
    </IntlProvider>
  );
  return container;
}

const headerRows = (): HTMLTableRowElement[] =>
  Array.from(renderTable().querySelectorAll('thead tr'));

const texts = (row: HTMLTableRowElement): string[] =>
  within(row)
    .getAllByRole('columnheader')
    .map((th) => th.textContent ?? '');

describe('table headers of nested struct fields', () => {
  it('name each nested struct over its own columns', () => {
    const [top, leaves] = headerRows();
    expect(texts(top)).toEqual([
      '#',
      'code',
      'occupation',
      'considered',
      'rent',
      'lease',
    ]);
    expect(texts(leaves)).toEqual([
      'start',
      'end',
      'start',
      'end',
      'start',
      'end',
    ]);
    const occupation = within(top).getByText('occupation').closest('th');
    expect(occupation).toHaveAttribute('colspan', '2');
    const code = within(top).getByText('code').closest('th');
    expect(code).toHaveAttribute('rowspan', '2');
    expect(within(leaves).getAllByTitle('considered.end')).toHaveLength(1);
  });

  it('alternate shades between consecutive nested structs', () => {
    const table = renderTable();
    const shade = (el: Element): string =>
      el.classList.contains('group-shade-odd')
        ? 'odd'
        : el.classList.contains('group-shade')
          ? 'even'
          : '-';
    const [top, leaves] = Array.from(table.querySelectorAll('thead tr'));
    expect(Array.from(top.querySelectorAll('th')).map(shade)).toEqual([
      '-',
      '-',
      'even',
      'odd',
      '-',
      'even',
    ]);
    const leafShades = Array.from(leaves.querySelectorAll('th')).map(shade);
    expect(leafShades).toEqual(['even', 'even', 'odd', 'odd', 'even', 'even']);
    const bodyShades = Array.from(
      table.querySelectorAll('tbody tr td.table-cell')
    ).map(shade);
    expect(bodyShades).toEqual([
      '-',
      'even',
      'even',
      'odd',
      'odd',
      '-',
      'even',
      'even',
    ]);
  });
});

const col = (...fieldPath: string[]) => ({
  label: fieldPath.join('.'),
  fieldPath,
  fieldType: { kind: 'TInt' } as Typ,
});

it('give each deeper level its own row', () => {
  expect(rows([col('a', 'b', 'c'), col('a', 'd'), col('e')])).toEqual([
    [
      { kind: 'group', path: ['a'], colSpan: 2, column: 0 },
      { kind: 'leaf', path: ['e'], rowSpan: 3, column: 2 },
    ],
    [
      { kind: 'group', path: ['a', 'b'], colSpan: 1, column: 0 },
      { kind: 'leaf', path: ['a', 'd'], rowSpan: 2, column: 1 },
    ],
    [{ kind: 'leaf', path: ['a', 'b', 'c'], rowSpan: 1, column: 0 }],
  ]);
});

it('number top-level nested structs, skipping plain columns', () => {
  expect(
    columnGroups([
      col('x'),
      col('a', 'b', 'c'),
      col('a', 'd'),
      col('e', 'f'),
      col('y'),
      col('g', 'h'),
    ])
  ).toEqual([undefined, 0, 0, 1, undefined, 2]);
});
