import type { Filter } from '../FilterPin';
import type { ListedTest } from '../generated/catala_types';
import type { TestMacro, TestState } from './types';

// The `gui` flag is now carried by the `test` union's constructor: a GUI
// entry wraps a full `Test`, a plain entry wraps a `TestSum`. These helpers
// read the fields that both variants share, plus the run metadata that lives
// on the `ListedTest` wrapper.
export function isGui(test: ListedTest): boolean {
  return test.test.kind === 'GUI';
}

export function testTitle(test: ListedTest): string {
  return test.test.kind === 'GUI'
    ? (test.test.value.title ?? '')
    : test.test.value.scope;
}

// A plain test has none: its title is its scope, and its file has a column.
export function testDescription(test: ListedTest): string {
  return test.test.kind == 'GUI' ? (test.test.value.description ?? '') : '';
}

// The name of the file the test lives in, without its directories. Both
// separators are looked for, since the path is whatever the host reported.
export function testFileName(test: ListedTest): string {
  return test.filename.split(/[/\\]/).pop() ?? test.filename;
}

export function testingScope(test: ListedTest): string {
  return test.test.kind == 'GUI'
    ? test.test.value.scope_tested
    : test.test.value.scope;
}

export function testMacro(success?: boolean): TestState {
  return success == true
    ? 'Success'
    : success == undefined
      ? 'Unknown'
      : 'Failed';
}

/**
 * Function to verify if a test passes all the filters
 * @param test checks the filters on this test
 * @param filters the pins of the search bar
 * @param filterScope the different Scopes that are filtered
 * @param filterGui tells if we want tests that are generated from the
 * testcase editor
 * @returns true if the tests matches conditions depending on the filters
 */
export function matchFilter(
  test: ListedTest,
  filters: Filter[],
  filterScope: string[],
  filterGui: boolean
): boolean {
  // Every `include` pin must match and no `exclude` pin may; `ignore` pins
  // do not count.
  let pinsMatch = filters.every((pin) => {
    if (pin.option == 'ignore') {
      return true;
    }
    let filter = pin.filter.toLowerCase().trim();
    let match =
      testTitle(test).toLowerCase().includes(filter) ||
      testDescription(test).toLowerCase().includes(filter) ||
      testingScope(test).toLowerCase().includes(filter) ||
      (test.relative_filename ?? test.filename).toLowerCase().includes(filter);
    return pin.option == 'include' ? match : !match;
  });
  let scopeFilter =
    filterScope.length == 0
      ? true
      : filterScope.some((value) => testingScope(test) == value);
  let guiFilter = filterGui ? isGui(test) : true;
  return pinsMatch && scopeFilter && guiFilter;
}

export function noFilter(
  filters: Filter[],
  filterScope: string[],
  filterGui: boolean
): boolean {
  return (
    filters.every((pin) => pin.option == 'ignore') &&
    filterScope.length == 0 &&
    filterGui == false
  );
}

// The state the tiles of the overview filter the tests on.
export type StateFilter = 'all' | 'passed' | 'failed';

// A test that was never run is neither passed nor failed.
export function matchState(test: TestMacro, state: StateFilter): boolean {
  switch (state) {
    case 'all':
      return true;
    case 'passed':
      return test.last_run?.success === true;
    case 'failed':
      return failed(test);
  }
}

// Explicitly `false`: a test that was never run has no `last_run` and does
// not belong with the failures.
function failed(test: TestMacro): boolean {
  return test.last_run?.success === false;
}

export function hasFailure(tests: TestMacro[]): boolean {
  return tests.some(failed);
}

/** Failed tests first, each part in the order it came in. */
export function failuresFirst(tests: TestMacro[]): TestMacro[] {
  return [...tests.filter(failed), ...tests.filter((test) => !failed(test))];
}

/** The titles that more than one test of the editor (GUI) has. An empty
 * title is not counted, nor are the other tests, whose title is their scope. */
export function duplicateTitles(tests: ListedTest[]): Set<string> {
  const seen = new Set<string>();
  const duplicates = new Set<string>();
  for (const test of tests) {
    if (!isGui(test)) continue;
    const title = testTitle(test);
    if (title === '') continue;
    if (seen.has(title)) duplicates.add(title);
    else seen.add(title);
  }
  return duplicates;
}

/** A plain test is never flagged, even if its scope is a duplicated title. */
export function hasDuplicateTitle(
  test: ListedTest,
  duplicates: Set<string>
): boolean {
  return isGui(test) && duplicates.has(testTitle(test));
}

export function scopesFromTests(tests: TestMacro[]): string[] {
  let allScopes = tests?.map((test) => testingScope(test)).sort();
  let scopes = [];
  let prev = '';
  for (let index = 0; index < allScopes!.length; index++) {
    const element = allScopes![index];
    if (prev != element) {
      scopes.push(element);
      prev = element;
    }
  }
  return scopes;
}
