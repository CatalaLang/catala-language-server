/** The cut of a text into the parts the filter pins match and the others. */
import { describe, it, expect } from 'vitest';
import type { Filter } from '../../src/FilterPin';
import { splitOnTerms } from '../../src/shared/util';

const include = (filter: string): Filter => ({ filter, option: 'include' });

describe('splitOnTerms', () => {
  it('without pins, the text is one unmatched chunk', () => {
    expect(splitOnTerms('Two children', [])).toEqual([
      { text: 'Two children', match: false },
    ]);
  });

  it('every occurrence of every include pin is matched, whatever the case', () => {
    expect(
      splitOnTerms('Two children, two', [include('TWO'), include('child')])
    ).toEqual([
      { text: 'Two', match: true },
      { text: ' ', match: false },
      { text: 'child', match: true },
      { text: 'ren, ', match: false },
      { text: 'two', match: true },
    ]);
  });

  it('exclude and ignore pins match nothing', () => {
    expect(
      splitOnTerms('Two children', [
        { filter: 'Two', option: 'exclude' },
        { filter: 'children', option: 'ignore' },
      ])
    ).toEqual([{ text: 'Two children', match: false }]);
  });

  it('a pin is plain text, not a regular expression', () => {
    expect(splitOnTerms('a.b (c)', [include('.'), include('(c)')])).toEqual([
      { text: 'a', match: false },
      { text: '.', match: true },
      { text: 'b ', match: false },
      { text: '(c)', match: true },
    ]);
  });
});
