import type { LanguageClient } from 'vscode-languageclient/node';
import * as vscode from 'vscode';
import { spawn } from 'child_process';
import { clerkPath, getCwd, shellArg } from '../shared/util_client';
import type { CatalaEntrypoint } from './lspRequests';
import { listEntrypoints } from './lspRequests';
import {
  focusDiffInCustomEditor,
  isOpenInCustomEditor,
  updateOpenCustomEditorWithResults,
} from './testCaseEditorProvider';
import { runTestScope } from '../test-case-editor/testCaseCompilerInterop';
import type {
  Diff,
  RuntimeValue,
  SourcePosition,
  TestOutputs,
  TestRunOutput,
  TestRunResults,
  FailedTraceAssert,
} from '../generated/catala_types';
import { logger } from './logger';

type ClerkLocation = {
  file: string;
  range: vscode.Range;
};

type ClerkScopeTestResult = {
  scope_name: string;
  success: boolean;
  /** Absent from the results of a clerk that does not report them. */
  failed_trace_assert?: FailedTraceAssert[];
  errors: Array<{
    // Absent when the failure does not come from clerk, e.g. one synthesized
    // by `ResultController.record`. Already read behind a guard.
    location?: ClerkLocation;
    message: string;
  }>;
  time: number;
};

type ClerkTestResult = {
  file: string;
  tests: {
    scopes: ClerkScopeTestResult[];
    'inline-tests': Array<{ cmd: string; success: boolean }>;
  };
};

type ScopeIndex = number;

type ClerkScopeCoverage = {
  index: ScopeIndex;
  name: string;
  location: ClerkLocation;
};

type ClerkCoverageLocations = Array<{
  range: vscode.Range;
  reached_by: number[];
  subtree: ClerkCoverageLocations;
}>;

type ClerkFileCoverage = {
  file: string;
  tree: ClerkCoverageLocations;
};

type ClerkCoverageResult = {
  scopes: Array<ClerkScopeCoverage>;
  locations: Array<ClerkFileCoverage>;
};

type ClerkTestAndCoverageResult = {
  'test-results': ClerkTestResult[];
  coverage: ClerkCoverageResult;
};

type ClerkTestRunResult = {
  results: ClerkTestAndCoverageResult;
  code: number;
  err_msg: string;
};

type TestScope = {
  label: string;
  scope: string;
  kind: 'GUI' | 'Test';
  range: vscode.Range;
};

export type TestScopeMap = Array<{
  path: string;
  scopes: TestScope[];
}>;

export class TestId {
  id: string;
  constructor(file: vscode.Uri, scope_name?: string) {
    this.id = scope_name ? `${file.path}:${scope_name}` : `${file.path}`;
  }
}

// Persists the last clerk test run in the workspace state so the General
// Tests view can recover it after a window reload.
// NB: the stored value goes through JSON serialization, so any `vscode.Range`
// it contains is rehydrated as a plain object (not a `vscode.Range` instance).
// Current consumers only read `file`/`scope_name`/`success`, so this is fine.
const LAST_TEST_RESULT_KEY = 'catala.lastTestResult';

type ResultType = ClerkScopeTestResult & { date: string };

// Whether the file exists. Any failure other than its absence (permissions,
// say) counts as present: the caller deletes on `false`.
export async function fileExists(uri: vscode.Uri): Promise<boolean> {
  try {
    await vscode.workspace.fs.stat(uri);
    return true;
  } catch (err) {
    return !(
      err instanceof vscode.FileSystemError && err.code === 'FileNotFound'
    );
  }
}

export class ResultController {
  constructor(private readonly storage: vscode.Memento) {}

  getResult(testId: TestId): ResultType | undefined {
    let result: ResultType | undefined = this.storage.get(
      `${LAST_TEST_RESULT_KEY}:${testId.id}`
    );
    return result;
  }

  /**
   * Records the outcome of a single scope, for the runs that do not go through
   * clerk: `testcase run` reports diffs and assertion failures where `refresh`
   * expects clerk's per-scope results. A cancelled run is ignored — it says
   * nothing about the test, and overwriting the last known result with a
   * fabricated failure would be worse than keeping it.
   */
  record(testId: TestId, scope_name: string, results: TestRunResults): void {
    if (results.kind === 'Cancelled') return;
    const failures =
      results.kind === 'Ok'
        ? results.value.assert_failures ||
          results.value.diffs.length > 0 ||
          results.value.failed_trace_assert.length > 0
        : true;
    this.storage.update(`${LAST_TEST_RESULT_KEY}:${testId.id}`, {
      scope_name,
      success: !failures,
      failed_trace_assert:
        results.kind === 'Ok' ? results.value.failed_trace_assert : [],
      errors: results.kind === 'Error' ? [{ message: results.value }] : [],
      time: 0,
      date: new Date().toISOString(),
    } satisfies ResultType);
  }

  /**
   * Drops the results of the tests that no longer exist, given every test the
   * workspace lists. A result whose test is not listed goes when:
   * - its file is listed: the scope was renamed or removed;
   * - its file is gone from the disk.
   * A file that exists but is not listed is kept: the server skips the files
   * that do not compile, and a test being edited must not lose its result.
   */
  async prune(listed: TestScopeMap): Promise<void> {
    const ids = new Set<string>();
    const listedFiles = new Set<string>();
    for (const { path, scopes } of listed) {
      const file = vscode.Uri.file(path);
      listedFiles.add(file.path);
      for (const { scope } of scopes) {
        const test_id = new TestId(file, scope);
        ids.add(test_id.id);
      }
    }
    const prefix = `${LAST_TEST_RESULT_KEY}:`;
    for (const key of this.storage.keys()) {
      if (!key.startsWith(prefix)) continue;
      const id = key.slice(prefix.length);
      if (ids.has(id)) continue;
      // `<file path>:<scope>`: the file path may hold a ':' too (`/c:/…` on
      // Windows), a scope name never does.
      const sep = id.lastIndexOf(':');
      if (sep < 0) continue;
      const filePath = id.slice(0, sep);
      // `filePath` is the path of a URI (`Uri.path`, `/c:/…` on Windows), not
      // a path of the system (`fsPath`): `Uri.from` takes it as it is, where
      // `Uri.file` expects a path of the system.
      if (
        listedFiles.has(filePath) ||
        !(await fileExists(vscode.Uri.from({ scheme: 'file', path: filePath })))
      ) {
        await this.storage.update(key, undefined);
      }
    }
  }

  refresh(result: ClerkTestRunResult): void {
    // Fire-and-forget: `update` returns a Thenable we don't need to await.
    for (const res of result.results['test-results']) {
      for (const scope_result of res.tests.scopes) {
        let testId = new TestId(
          vscode.Uri.file(res.file),
          scope_result.scope_name
        );
        let resultScope: ResultType = {
          ...scope_result,
          date: new Date().toISOString(),
        };
        void this.storage.update(
          `${LAST_TEST_RESULT_KEY}:${testId.id}`,
          resultScope
        );
      }
    }
  }
}

class TestMap {
  private map: Map<string, vscode.TestItem>;
  constructor() {
    this.map = new Map();
  }
  clear(): void {
    this.map.clear();
  }
  set(id: TestId, test: vscode.TestItem): void {
    this.map.set(id.id, test);
  }
  get(id: TestId): vscode.TestItem | undefined {
    return this.map.get(id.id);
  }
}

async function clerkRunTest(
  cwd: string,
  paths: string[],
  cancellation: vscode.CancellationToken,
  with_coverage?: boolean
): Promise<ClerkTestRunResult | Error> {
  const args = ['test', '--json']
    .concat(with_coverage ? ['--code-coverage'] : [])
    .concat(paths);
  return new Promise((resolve) => {
    const useShell = process.platform === 'win32';
    const proc = spawn(clerkPath, useShell ? args.map(shellArg) : args, {
      ...(cwd && { cwd }),
      shell: useShell,
    });
    cancellation.onCancellationRequested((_) => {
      proc.kill(2);
      resolve(new Error('Clerk run canceled'));
    });
    let output = '';
    proc.stdout.on('data', (data) => {
      output += data;
    });
    let stderr = '';
    proc.stderr.on('data', (data) => {
      stderr += data;
    });
    proc.on('close', (code: number | null) => {
      try {
        const results = JSON.parse(
          output.toString()
        ) as ClerkTestAndCoverageResult;
        if (results?.['test-results']) {
          resolve({ results, code: code ?? 0, err_msg: stderr });
        } else {
          resolve(new Error('Clerk run failed:\n' + stderr));
        }
      } catch (e) {
        resolve(new Error('Clerk run failed:\n' + e + '\n' + stderr));
      }
    });
  });
}

function firstDiffLocation(
  diffs: Diff[],
  outputs: TestOutputs,
  file: vscode.Uri
): vscode.Location | undefined {
  if (!diffs.length) return;
  const first = diffs[0];
  const seg0 = first.path[0];
  if (seg0?.kind !== 'StructField') return;

  const field = seg0.value;
  const out = outputs.get(field);
  const pos: SourcePosition | undefined = out?.value?.pos;
  if (!pos) return;

  // SourcePosition is 1-based; VS Code expects 0-based
  const range = new vscode.Range(
    new vscode.Position(pos.start_line - 1, pos.start_column - 1),
    new vscode.Position(pos.end_line - 1, pos.end_column - 1)
  );
  return new vscode.Location(file, range);
}

function formatDiffs(diffs: Diff[]): string {
  const seg = (s: Diff['path'][number]): string => {
    switch (s.kind) {
      case 'StructField':
        return `.${s.value}`;
      case 'ListIndex':
        return `[${s.value}]`;
      case 'TupleIndex':
        return `(${s.value})`;
      case 'EnumPayload':
        return `<${s.value}>`;
    }
  };
  const pp = (rv: RuntimeValue): string => {
    switch (rv.value.kind) {
      case 'Bool':
      case 'Integer':
      case 'Decimal':
        return String(rv.value.value);
      case 'Money':
        return `$${(rv.value.value / 100).toFixed(2)}`;
      case 'Date': {
        const d = rv.value.value;
        return `|${d.year}-${String(d.month).padStart(2, '0')}-${String(d.day).padStart(2, '0')}|`;
      }
      case 'Duration':
        return JSON.stringify(rv.value.value);
      case 'Enum':
        return `${rv.value.value[0].enum_name}.${rv.value.value[1][0]}`;
      case 'Struct':
        return rv.value.value[0].struct_name;
      case 'Array':
        return `[${rv.value.value.map(pp).join(', ')}]`;
      default:
        return '<value>';
    }
  };
  return diffs
    .map(
      (d) =>
        `Diff at ${d.path.map(seg).join('')}:\n  expected: ${pp(
          d.expected
        )}\n  actual:   ${pp(d.actual)}`
    )
    .join('\n\n');
}

// Already-rendered strings: the comparison was done by the compiler, against
// the trace, so nothing is re-formatted here.
function formatVariableFailures(failures: FailedTraceAssert[]): string {
  return failures
    .map(
      (f) =>
        `Variable ${f.name}:\n  expected: ${f.expected}\n  actual:   ${
          f.current_value ?? '<not found in trace>'
        }`
    )
    .join('\n\n');
}

// A run counts as failed if an assertion failed, an output differs from what
// was expected, or an auxiliary variable does not match its expected value.
function hasTestFailures(out: TestRunOutput): boolean {
  return (
    out.assert_failures ||
    (out.diffs ?? []).length > 0 ||
    (out.failed_trace_assert ?? []).length > 0
  );
}

// Shared helper to apply results to a single TestItem and report to a TestRun
function applyResultsToTestItem(
  tr: vscode.TestRun,
  item: vscode.TestItem,
  file: vscode.Uri,
  results: TestRunResults
): void {
  if (results.kind === 'Ok') {
    const out = results.value;
    const diffs = out.diffs ?? [];
    const variableFailures = out.failed_trace_assert ?? [];
    if (hasTestFailures(out)) {
      // Prefer focusing the custom editor and displaying diffs there when
      // run from controller; location still attached for Test Explorer
      const msg = new vscode.TestMessage(
        [formatDiffs(diffs), formatVariableFailures(variableFailures)]
          .filter((str) => str !== '')
          .join('\n\n')
      );
      const loc = firstDiffLocation(diffs, out.test_outputs, file);
      if (loc) msg.location = loc;
      tr.failed(item, msg);
    } else {
      tr.passed(item);
    }
  } else if (results.kind === 'Cancelled') {
    tr.skipped(item);
  } else {
    tr.errored(item, new vscode.TestMessage(results.value));
  }
}

async function processGUITest(
  run: vscode.TestRun,
  test: vscode.TestItem,
  file: string,
  scope: string,
  focus: boolean
): Promise<void> {
  try {
    const uri = vscode.Uri.file(file);
    const res: TestRunResults = await runTestScope(file, scope, false);
    if (res.kind === 'Ok') {
      if (hasTestFailures(res.value) && focus) {
        await focusDiffInCustomEditor(uri, scope, res);
      } else {
        await updateOpenCustomEditorWithResults(uri, scope, res);
      }
    }
    applyResultsToTestItem(run, test, uri, res);
  } catch (e) {
    run.errored(test, new vscode.TestMessage(String(e)));
  }
}

const gui_test_tag: vscode.TestTag = new vscode.TestTag('GUI');
function populateTestHierarchy(
  ctrl: vscode.TestController,
  test_map: TestMap,
  pred_item: vscode.TestItem,
  cwd: vscode.Uri,
  path: string[],
  scopes: TestScope[]
): void {
  if (path.length == 0) {
    test_map.set(new TestId(cwd), pred_item);
    scopes.forEach((scope) => {
      const id: TestId = new TestId(cwd, scope.scope);
      const item: vscode.TestItem = ctrl.createTestItem(
        id.id,
        scope.kind == 'GUI' ? '👁 ' + scope.label : scope.label,
        cwd
      );
      item.range = scope.range;
      item.tags = scope.kind == 'GUI' ? [gui_test_tag] : [];
      test_map.set(id, item);
      pred_item.children.add(item);
    });
  } else {
    var cur_item: vscode.TestItem;
    const uri = vscode.Uri.joinPath(cwd, path[0]);
    const id = uri.path;
    if (pred_item?.children.get(id)) {
      cur_item = pred_item.children.get(id)!;
    } else {
      cur_item = ctrl.createTestItem(id, path[0], uri);
      pred_item?.children.add(cur_item);
    }
    populateTestHierarchy(ctrl, test_map, cur_item, uri, path.slice(1), scopes);
  }
}

function populateTestItems(
  ctrl: vscode.TestController,
  test_map: TestMap,
  path: string,
  scopes: TestScope[]
): void {
  const uri = vscode.Uri.file(path);
  const cwd = getCwd(path);
  if (cwd) {
    const cwd_uri = vscode.Uri.file(cwd);
    // URI paths always use '/', even on Windows — not path.sep.
    const file_path = uri.path.replace(cwd_uri.path + '/', '').split('/');
    const first_id_uri = vscode.Uri.joinPath(cwd_uri, file_path[0]);
    const item: vscode.TestItem =
      ctrl.items.get(first_id_uri.path) ??
      ctrl.createTestItem(first_id_uri.path, file_path[0], first_id_uri);
    populateTestHierarchy(
      ctrl,
      test_map,
      item,
      first_id_uri,
      file_path.slice(1),
      scopes
    );
    if (!ctrl.items.get(first_id_uri.path)) ctrl.items.add(item);
  }
}

function getAllTests(acc: vscode.TestItem[], testItem: vscode.TestItem): void {
  acc.push(testItem);
  testItem.children.forEach((i) => getAllTests(acc, i));
}

function getAllTestsToRun(
  ctrl: vscode.TestController,
  request: vscode.TestRunRequest
): readonly vscode.TestItem[] {
  // No list at all ("Run All"): every test. An empty list: none of them.
  if (request.include == undefined) {
    const all_tests: vscode.TestItem[] = new Array();
    ctrl.items.forEach((i) => getAllTests(all_tests, i));
    return all_tests;
  }

  return request.include;
}

class FileCoverageWithDetails extends vscode.FileCoverage {
  private details: vscode.FileCoverageDetail[];

  private constructor(
    fileCoverage: vscode.FileCoverage,
    details: readonly vscode.FileCoverageDetail[]
  ) {
    super(
      fileCoverage.uri,
      fileCoverage.statementCoverage,
      fileCoverage.branchCoverage,
      fileCoverage.declarationCoverage,
      fileCoverage.includesTests
    );
    this.details = [...details];
  }

  public static fromDetails(
    uri: vscode.Uri,
    details: readonly vscode.FileCoverageDetail[]
  ): FileCoverageWithDetails {
    const fileCoverage = vscode.FileCoverage.fromDetails(uri, details);
    return new FileCoverageWithDetails(fileCoverage, details);
  }

  public async getDetails(): Promise<vscode.FileCoverageDetail[]> {
    vscode.window.showInformationMessage(
      `Getting details: ${this.details.length}`
    );
    return this.details;
  }
}

function updateTestItemWithClerkResult(
  test_item: vscode.TestItem,
  run: vscode.TestRun,
  scopeTest: ClerkScopeTestResult
): void {
  const failed_trace_assert = scopeTest.failed_trace_assert ?? [];
  if (scopeTest.success && failed_trace_assert.length === 0) {
    run.passed(test_item, scopeTest.time);
  } else {
    const messages = scopeTest.errors.map((error) => {
      const msg = new vscode.TestMessage(error.message);
      if (error.location) {
        // Uri.file, not Uri.parse: error.location.file is an OS path.
        msg.location = new vscode.Location(
          vscode.Uri.file(error.location.file),
          error.location.range
        );
      }
      return msg;
    });
    // A scope can succeed and still have mismatching variables, in which case
    // clerk reports no error: without this the test would fail with no message.
    if (failed_trace_assert.length > 0) {
      messages.push(
        new vscode.TestMessage(formatVariableFailures(failed_trace_assert))
      );
    }
    if (scopeTest.scope_name == 'compilation')
      test_item.children.forEach((item) =>
        run.failed(item, messages, scopeTest.time)
      );
    run.failed(test_item, messages, scopeTest.time);
  }
}

function fold_tree(
  acc: vscode.StatementCoverage[],
  trees: ClerkCoverageLocations
): vscode.StatementCoverage[] {
  for (var { range, reached_by, subtree } of trees) {
    acc.push(new vscode.StatementCoverage(reached_by.length, range));
    fold_tree(acc, subtree);
  }
  return acc;
}

function testEntrypointsToTestScopeMap(
  entrypoints: Array<CatalaEntrypoint>
): TestScopeMap {
  let map: Map<string, TestScope[]> = new Map();
  entrypoints.forEach((e) => {
    if (e.entrypoint.kind == 'Test' && e.entrypoint.value.kind == 'Test') {
      const test: TestScope = {
        label: e.entrypoint.value.value.scope,
        scope: e.entrypoint.value.value.scope,
        kind: 'Test',
        range: e.range,
      };
      const prev_arr = map.get(e.path) ?? [];
      map.set(e.path, [...prev_arr, test]);
    } else if (
      e.entrypoint.kind == 'Test' &&
      e.entrypoint.value.kind == 'GUI'
    ) {
      const gui_test: TestScope = {
        label: e.entrypoint.value.value.title ?? e.entrypoint.value.value.scope,
        scope: e.entrypoint.value.value.scope,
        kind: 'GUI',
        range: e.range,
      };
      const prev_arr = map.get(e.path) ?? [];
      map.set(e.path, [...prev_arr, gui_test]);
    }
  });
  return Array.from(map).map((e) => {
    return { path: e[0], scopes: e[1] };
  });
}

type RunHandler = (
  request: vscode.TestRunRequest,
  cancellation: vscode.CancellationToken,
  with_coverage?: boolean
) => Promise<void>;

function makeRunHandler(
  ctrl: vscode.TestController,
  test_map: TestMap,
  resultController: ResultController,
  currentCwd: () => string | undefined,
  focus: boolean
): RunHandler {
  const runHandler = async (
    request: vscode.TestRunRequest,
    cancellation: vscode.CancellationToken,
    with_coverage?: boolean
  ): Promise<void> => {
    const cwd = currentCwd();
    // An empty list asks for no test: without a path, clerk would test the
    // whole project.
    if (cwd == undefined || request.include?.length === 0) {
      return;
    }
    const run: vscode.TestRun = ctrl.createTestRun(request);
    const testFiles =
      request.include
        // fsPath, not path: clerk needs the OS path, not the URI form.
        ?.map(({ uri }) => uri?.fsPath)
        ?.filter((p) => p !== undefined) ?? [];
    const testsToRun = getAllTestsToRun(ctrl, request);
    // Mark all tests as started before calling 'clerk test'
    testsToRun.forEach((test) => run.started(test));
    try {
      const thread: Promise<ClerkTestRunResult | Error> = clerkRunTest(
        cwd,
        testFiles,
        cancellation,
        with_coverage
      );
      cancellation.onCancellationRequested((_) => run.end());
      const clerk_test_result = await thread;
      if (clerk_test_result instanceof Error) throw clerk_test_result;
      resultController.refresh(clerk_test_result);
      const { results } = clerk_test_result;
      // Opening an editor on its diffs is for a run of one test: a larger run
      // would open one tab per failure, each taking the focus.
      const single =
        results['test-results'].flatMap(({ tests }) => tests.scopes).length ===
        1;
      let test_gui_threads: Array<Promise<void>> = [];
      results['test-results'].forEach(({ file, tests }) => {
        tests.scopes.forEach((scope_test_result) => {
          const scope_name_opt =
            scope_test_result.scope_name == 'compilation'
              ? undefined
              : scope_test_result.scope_name;
          const test_id = new TestId(vscode.Uri.file(file), scope_name_opt);
          const test_item = test_map.get(test_id);
          if (test_item) {
            if (
              !with_coverage &&
              test_item.tags[0] === gui_test_tag &&
              scope_test_result.scope_name &&
              // A passing test needs `testcase run` only to clear the diffs
              // of its open editor.
              (!scope_test_result.success ||
                isOpenInCustomEditor(vscode.Uri.file(file)))
            ) {
              const gui_thread: Promise<void> = processGUITest(
                run,
                test_item,
                file,
                scope_test_result.scope_name,
                focus && single
              );
              test_gui_threads.push(gui_thread);
            } else {
              updateTestItemWithClerkResult(test_item, run, scope_test_result);
            }
          }
        });

        if (with_coverage) {
          results.coverage.locations.forEach(({ file, tree }) => {
            const statements = fold_tree([], tree);
            run.addCoverage(
              FileCoverageWithDetails.fromDetails(
                vscode.Uri.file(file),
                statements
              )
            );
          });
        }
      });
      // Await GUI tests processing
      await Promise.all(test_gui_threads);
    } catch (error) {
      const msg = new vscode.TestMessage(
        error instanceof Error ? error.message : String(error)
      );
      testsToRun.forEach((test) => run.errored(test, msg));
      console.error('Error while processing test results: ', msg);
      vscode.window.showErrorMessage(
        'Unexpected error while executing tests. Check the console logs for more details...'
      );
    }
    run.end();
  };
  return runHandler;
}

/** The tests of the workspace, listed once for the Test Explorer and the panel. */
export type TestCatalog = {
  testMap: TestMap;
  entrypoints: CatalaEntrypoint[];
  cwd: string | undefined;
  refresh: () => Promise<void>;
};

export async function initTests(
  context: vscode.ExtensionContext,
  client: LanguageClient,
  ctrl: vscode.TestController,
  resultController: ResultController
): Promise<TestCatalog> {
  context.subscriptions.push(ctrl);
  const test_map: TestMap = new TestMap();

  const updateTestScopes = async (): Promise<void> => {
    const entrypoints = await listEntrypoints(
      client,
      [{ kind: 'GUI' }, { kind: 'Test' }],
      undefined,
      false,
      true
    ).finally(() => ctrl.items.replace([]));

    const test_scopes_map: TestScopeMap =
      testEntrypointsToTestScopeMap(entrypoints);
    test_map.clear();
    test_scopes_map.forEach(({ path, scopes }) =>
      populateTestItems(ctrl, test_map, path, scopes)
    );
    catalog.entrypoints = entrypoints;
    if (test_scopes_map.length > 0) {
      catalog.cwd = getCwd(test_scopes_map[0].path);
    }
    // The listing covers the whole workspace: the time to forget the results
    // of the tests that are gone.
    await resultController.prune(test_scopes_map);
  };

  const catalog: TestCatalog = {
    testMap: test_map,
    entrypoints: [],
    cwd: undefined,
    refresh: updateTestScopes,
  };

  updateTestScopes();

  ctrl.refreshHandler = async (_token): Promise<void> =>
    await updateTestScopes();

  const testRunHandler = makeRunHandler(
    ctrl,
    test_map,
    resultController,
    () => catalog.cwd,
    true
  );

  ctrl.createRunProfile(
    'Run tests',
    vscode.TestRunProfileKind.Run,
    testRunHandler,
    true,
    undefined,
    false
  );

  const profile = ctrl.createRunProfile(
    'Run tests with coverage',
    vscode.TestRunProfileKind.Coverage,
    (a, b) => testRunHandler(a, b, true),
    true,
    undefined,
    false
  );

  profile.loadDetailedCoverage = async (
    _testRun: vscode.TestRun,
    coverage: vscode.FileCoverage,
    _token: vscode.CancellationToken
  ): Promise<vscode.FileCoverageDetail[]> => {
    return coverage instanceof FileCoverageWithDetails
      ? await coverage.getDetails()
      : [];
  };

  // Update when button run is pressed in testcase ui
  // Bridge: allow the custom editor to report results back to the Test Explorer
  context.subscriptions.push(
    vscode.commands.registerCommand(
      'catala.testcase.reportResult',
      async (file: vscode.Uri, scope: string, results: TestRunResults) => {
        await updateTestScopes();
        // Find the test item for this file/scope
        let item: vscode.TestItem | undefined = test_map.get(
          new TestId(file, scope)
        );
        if (!item) return;
        // Create a synthetic run to update status
        const req = new vscode.TestRunRequest([item]);
        const tr = ctrl.createTestRun(req);
        applyResultsToTestItem(tr, item, file, results);
        tr.end();
      }
    )
  );

  return catalog;
}

type RunTestArgs =
  | { kind: 'all' }
  | { kind: 'scope'; tests: { filename: vscode.Uri; scope: string }[] };

export async function runTestVscode(
  catalog: TestCatalog,
  testController: vscode.TestController,
  resultController: ResultController,
  args: RunTestArgs
): Promise<void> {
  const testMap = catalog.testMap;
  let runTest = makeRunHandler(
    testController,
    testMap,
    resultController,
    () => catalog.cwd,
    false
  );
  let request: vscode.TestRunRequest;
  if (args.kind == 'all') {
    let items = [...testController.items].map(([, item]) => item);
    request = new vscode.TestRunRequest(items);
  } else {
    let testItems = [];
    for (let test of args.tests) {
      const testItem = testMap.get(new TestId(test.filename, test.scope));
      if (testItem == undefined) {
        logger.log(
          `Test ${test.scope} not found in ${test.filename.fsPath}, skipped`
        );
        continue;
      }
      testItems.push(testItem);
    }
    request = new vscode.TestRunRequest(testItems);
  }
  await runTest(request, new vscode.CancellationTokenSource().token, false);
}
