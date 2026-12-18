import { type WebviewApi } from 'vscode-webview';

import type { Filter } from '../FilterPin';
import type { ListedTest } from '../generated/catala_types';

export type TestState = 'Success' | 'Loading' | 'Failed' | 'Unknown';

// [loading]: a run of the test was asked for and its result has not come back
// yet. Kept here rather than in the components that show the test, which do
// not see the result come back.
export type TestMacro = ListedTest & { loading?: boolean };

export type TestItemArg = {
  vscode: WebviewApi<unknown>;
  test: TestMacro;
  filters: Filter[];
  onRun: (testId: string) => void;
  // Another test has the same title
  duplicateTitle: boolean;
};

export type CardGridArg = {
  vscode: WebviewApi<unknown>;
  filteredScope: string[];
  tests: TestMacro[];
  filters: Filter[];
  onRun: (testId: string) => void;
  duplicateTitles: Set<string>;
};
