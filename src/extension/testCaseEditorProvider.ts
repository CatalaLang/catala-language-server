import * as vscode from 'vscode';
import { logger } from './logger';
import { assertUnreachable } from '../shared/util';

import type {
  ParseResults,
  TestList,
  TestRunResults,
  TraceData,
  UpMessage,
} from '../generated/catala_types';
import {
  type DownMessage,
  readUpMessage,
  writeDownMessage,
  writeWebviewSettings,
} from '../generated/catala_types';
import * as path from 'path';
import PQueue from 'p-queue';
import {
  runTestScope,
  parseTestFile,
  generate,
  getAvailableScopes,
  runRebuiltTest,
  retargetBrokenTest,
} from '../test-case-editor/testCaseCompilerInterop';
import { renameIfNeeded } from '../test-case-editor/testCaseUtils';
import { CatalaTestCaseDocument } from '../shared/CatalaTestCaseDocument';
import type { CheckTraceAssert } from './lspRequests';
import { getCwd } from '../shared/util_client';
import { TraceEditorProvider } from './traceEditorProvider';
import { runTrace } from '../trace-editor/traceRunner';
import type { TraceElement } from '../trace-editor/traceUtils';
import type { SettingsSource } from './settingsStore';
import { fileLanguage } from '../shared/settings';
import type { ResultController } from './testAndCoverage';
import { TestId } from './testAndCoverage';

export async function parseContents(
  content: Uint8Array,
  uri: vscode.Uri,
  language: string
): Promise<ParseResults> {
  const documentText = new TextDecoder('utf-8').decode(content);
  return await parseTestFile(documentText, uri.fsPath, language);
}

export async function testScopePicker(
  document: CatalaTestCaseDocument
): Promise<TestList> {
  try {
    const ws = vscode.workspace.getWorkspaceFolder(document.uri);
    const wsPath = ws?.uri.fsPath;
    const entries = (await vscode.commands.executeCommand(
      'catala.listTestableScopes',
      wsPath
    )) as { path: string; scopes: string[] }[];

    const browseItem: vscode.QuickPickItem = {
      label: '$(folder-opened) Choose from file…',
      alwaysShow: true,
    };

    const scopeItems: vscode.QuickPickItem[] = entries.flatMap((e) =>
      e.scopes.map((scope) => ({
        label: scope,
        description: e.path,
      }))
    );

    const picked = await vscode.window.showQuickPick(
      [
        browseItem,
        {
          label: 'Catala scopes',
          kind: vscode.QuickPickItemKind.Separator,
        },
        ...scopeItems,
      ],
      {
        matchOnDescription: true,
        placeHolder: 'Select a scope to create a test',
      }
    );

    if (!picked) return [];

    let filename: string | undefined;
    let scopeUnderTest: string | undefined;

    if (picked === browseItem) {
      const fileUri = await vscode.window.showOpenDialog({
        filters: {
          'Catala Files': ['catala_fr', 'catala_en', 'catala_pl'],
        },
      });
      if (!fileUri?.[0]) return [];
      filename = fileUri[0].fsPath;

      const scopes = await getAvailableScopes(filename);
      const pickedScope = await vscode.window.showQuickPick(
        scopes.map((s) => ({ label: s.name })),
        {
          placeHolder: `Select a scope in ${path.basename(filename)}`,
        }
      );
      if (!pickedScope) return [];
      scopeUnderTest = pickedScope.label;
    } else {
      scopeUnderTest = picked.label;
      filename = picked.description;
    }

    if (!filename || !scopeUnderTest) return [];

    const results = await generate(scopeUnderTest, filename, false, true);
    if (results.kind === 'Results') {
      const newTest = results.value;

      const currentTests = document.parseResults;
      if (currentTests.kind === 'Results') {
        newTest[0] = renameIfNeeded(currentTests.value, newTest[0]);
        const updatedTests = [...currentTests.value, newTest[0]];

        document.scheduleChange(updatedTests, false);

        return updatedTests;
      }
    } else {
      vscode.window.showErrorMessage(
        `Failed to generate test: ${results.value}`
      );
    }
  } catch (err) {
    logger.log(
      `OpenTestScopePicker failed: ${
        err instanceof Error ? err.message : String(err)
      }`
    );
  }
  return [];
}

// This class contains the 'backend' part of the test case editor that
// sets up the UI, provide initial data and exchanges messages with the
// web view whose entry point is in `uiEntryPoint.ts`
export class TestCaseEditorProvider
  implements vscode.CustomEditorProvider<CatalaTestCaseDocument>
{
  private testQueue: PQueue;

  private _onDidChangeCustomDocument = new vscode.EventEmitter<
    vscode.CustomDocumentEditEvent<CatalaTestCaseDocument>
  >();
  public readonly onDidChangeCustomDocument =
    this._onDidChangeCustomDocument.event;

  constructor(
    private readonly context: vscode.ExtensionContext,
    private resultController: ResultController,
    /** dist-relative path to the emitted `codicon.css`. */
    private readonly codiconsCssPath: string,
    private readonly checkTraceAssert: CheckTraceAssert,
    private readonly settings: SettingsSource
  ) {
    this.testQueue = new PQueue({ concurrency: 1 });
    this.resultController = resultController;
  }

  async saveCustomDocument(
    document: CatalaTestCaseDocument,
    cancellation: vscode.CancellationToken
  ): Promise<void> {
    await document.save(cancellation);
    // Say where a broken test's save went, and when nothing was written.
    if (document.parseResults.kind !== 'BrokenTest') return;
    const rebuilt = document.rebuilt;
    if (rebuilt === undefined || rebuilt.length === 0) {
      vscode.window.showInformationMessage(
        vscode.l10n.t(
          'Nothing to save yet: this test has no rebuild to write. Your original values, shown on the left, are untouched.'
        )
      );
      return;
    }
    vscode.window.setStatusBarMessage(
      vscode.l10n.t(
        'Saved the working copy to {0}. The original is untouched.',
        document.parseResults.value.working_copy
      ),
      8000
    );
  }

  saveCustomDocumentAs(
    document: CatalaTestCaseDocument,
    destination: vscode.Uri,
    cancellation: vscode.CancellationToken
  ): Thenable<void> {
    return document.saveAs(destination, cancellation);
  }

  revertCustomDocument(
    document: CatalaTestCaseDocument,
    cancellation: vscode.CancellationToken
  ): Thenable<void> {
    return document.revert(cancellation);
  }

  backupCustomDocument(
    document: CatalaTestCaseDocument,
    context: vscode.CustomDocumentBackupContext,
    cancellation: vscode.CancellationToken
  ): Thenable<vscode.CustomDocumentBackup> {
    return document.backup(context.destination, cancellation);
  }

  async openCustomDocument(
    uri: vscode.Uri,
    openContext: vscode.CustomDocumentOpenContext,
    _token: vscode.CancellationToken
  ): Promise<CatalaTestCaseDocument> {
    // Read document
    const document = await CatalaTestCaseDocument.create(
      uri,
      openContext.backupId
    );

    const docChangeSubscription = document.onDidChange((e) => {
      this._onDidChangeCustomDocument.fire(e);
    });
    document.onDidDispose(() => {
      docChangeSubscription.dispose();
    });

    return document;
  }

  public static register(
    context: vscode.ExtensionContext,
    settings: SettingsSource,
    resultController: ResultController,
    codiconsCssPath: string,
    checkTraceAssert: CheckTraceAssert
  ): vscode.Disposable {
    const provider = new TestCaseEditorProvider(
      context,
      resultController,
      codiconsCssPath,
      checkTraceAssert,
      settings
    );
    logger.log(`Registering ${TestCaseEditorProvider.viewType}`);
    const providerRegistration = vscode.window.registerCustomEditorProvider(
      TestCaseEditorProvider.viewType,
      provider,
      {
        supportsMultipleEditorsPerDocument: false,
        webviewOptions: {
          retainContextWhenHidden: true,
        },
      }
    );
    return providerRegistration;
  }

  async resolveCustomEditor(
    document: CatalaTestCaseDocument,
    webviewPanel: vscode.WebviewPanel,
    _token: vscode.CancellationToken
  ): Promise<void> {
    const checkTraceAssert = await this.checkTraceAssert(
      getCwd(document.uri.fsPath) ?? path.dirname(document.uri.fsPath)
    );
    let following: vscode.Disposable = new vscode.Disposable(() => {});
    const config = vscode.workspace.getConfiguration('catala');
    const isCustomEditorEnabled = config.get<boolean>(
      'enableCustomTestCaseEditor'
    );

    if (!isCustomEditorEnabled) {
      // If the custom editor is not enabled, show the default text editor
      await vscode.commands.executeCommand(
        'vscode.openWith',
        document.uri,
        'default'
      );
      return;
    }

    webviewPanel.webview.options = {
      enableScripts: true,
    };

    webviewPanel.webview.html = this.getHtmlForWebview(
      webviewPanel.webview,
      document.uri.fsPath
    );

    // We want to restrict shell -> webview messages to instances
    // of DownMessage
    function postMessageToWebView(message: DownMessage): void {
      webviewPanel.webview.postMessage(writeDownMessage(message));
    }
    TestCaseEditorProvider.registerWebview(
      document.uri,
      postMessageToWebView,
      webviewPanel
    );

    function postUpdate(results: ParseResults = document.parseResults): void {
      postMessageToWebView({
        kind: 'Update',
        value: {
          results,
          working_copy_saved: document.workingCopySaved,
          original_reads: document.originalReads,
        },
      });
    }

    async function runTest(
      fileName: string,
      scope: string,
      trace: boolean
    ): Promise<TestRunResults> {
      return runTestScope(fileName, scope, trace);
    }

    function applyGuiEdit(
      typed_msg: Extract<UpMessage, { kind: 'GuiEdit' }>
    ): void {
      // An edit to a broken test is an edit to its rebuild.
      if (document.parseResults.kind === 'BrokenTest') {
        document.setRebuilt(typed_msg.value[0], typed_msg.value[1]);
        return;
      }
      document.scheduleChange(typed_msg.value[0], typed_msg.value[1]);
    }

    async function sendTrace(): Promise<void> {
      const parsed = document.parseResults;
      if (parsed.kind !== 'Results') {
        return;
      }
      for (const test of parsed.value) {
        const result = await runTrace(document.uri.fsPath, test.testing_scope);
        if (!result.ok) {
          logger.log(
            `Could not compute trace for scope ${test.testing_scope}: ${result.error}`
          );
          continue;
        }
        webviewPanel.webview.postMessage({
          kind: 'trace',
          scope: test.testing_scope,
          trace: result.trace,
        });
      }
    }

    webviewPanel.webview.onDidReceiveMessage(async (message: unknown) => {
      if (
        message !== null &&
        typeof message === 'object' &&
        (message as { kind?: unknown }).kind === 'openTraceEditor'
      ) {
        const scope = (message as { scope?: unknown }).scope;
        const scopeStr = typeof scope === 'string' ? scope : undefined;
        const trace = (message as { trace?: TraceElement[] }).trace;
        const parsed = document.parseResults;
        const test =
          scopeStr !== undefined && parsed.kind === 'Results'
            ? parsed.value.find((t) => t.testing_scope === scopeStr)
            : undefined;
        await TraceEditorProvider.openWith(document.uri, {
          scope: scopeStr,
          test,
          trace,
        });
        return;
      }
      const typed_msg = readUpMessage(message);
      switch (typed_msg.kind) {
        case 'Ready': {
          logger.log(`Got ready message from webview, sending parsed document`);
          following.dispose();
          following = this.settings.follow(webviewPanel.webview);
          postUpdate();
          TestCaseEditorProvider.markReady(document.uri);
          void sendTrace();
          break;
        }
        case 'GuiEdit': {
          applyGuiEdit(typed_msg);
          break;
        }
        case 'TestRunRequest': {
          // The last keystroke may still sit in the batching window.
          document.flushPendingEdits();
          // A broken test runs its rebuild from memory; no save first.
          if (document.parseResults.kind === 'BrokenTest') {
            const rebuilt = document.rebuilt;
            postMessageToWebView({
              kind: 'TestRunResults',
              value: {
                scope: typed_msg.value.scope,
                reset_outputs: typed_msg.value.reset_outputs,
                results:
                  rebuilt === undefined || rebuilt.length === 0
                    ? { kind: 'Error', value: 'Nothing to run yet.' }
                    : await runRebuiltTest(
                        rebuilt,
                        typed_msg.value.scope,
                        document.language,
                        document.uri.fsPath
                      ),
              },
            });
            break;
          }
          // Always save before running the test (no prompt)
          try {
            await saveSpecificDocument(document.uri);
          } catch (err) {
            postMessageToWebView({
              kind: 'TestRunResults',
              value: {
                scope: typed_msg.value.scope,
                reset_outputs: typed_msg.value.reset_outputs,
                results: {
                  kind: 'Error',
                  value:
                    'Failed to save before running: ' +
                    (err instanceof Error ? err.message : String(err)),
                },
              },
            });
            void vscode.commands.executeCommand(
              'catala.testcase.reportResult',
              document.uri,
              typed_msg.value.scope,
              { kind: 'Cancelled' }
            );
            return;
          }

          const { scope, reset_outputs, has_trace_assert } = typed_msg.value;
          if (reset_outputs) {
            const confirmation = await vscode.window.showInformationMessage(
              vscode.l10n.t(
                'Replace expected outputs with test run results. Are you sure?'
              ),
              { modal: true },
              { title: vscode.l10n.t('Replace'), action: 'Reset' }
            );

            if (confirmation?.action !== 'Reset') {
              postMessageToWebView({
                kind: 'TestRunResults',
                value: {
                  scope,
                  reset_outputs,
                  results: { kind: 'Cancelled' },
                },
              });
              void vscode.commands.executeCommand(
                'catala.testcase.reportResult',
                document.uri,
                scope,
                { kind: 'Cancelled' }
              );
              return;
            }
          }

          const results = await this.testQueue.add(() =>
            runTest(
              document.uri.fsPath,
              scope,
              has_trace_assert && checkTraceAssert
            )
          );

          // This run does not go through clerk, so nothing else would record
          // it: without this the view would keep showing the
          // outcome of the previous run for that scope.
          this.resultController.record(
            new TestId(document.uri, scope),
            scope,
            results
          );

          // This run does not go through clerk, so nothing else would record
          // it: without this the General Tests view would keep showing the
          // outcome of the previous run for that scope.
          this.resultController.record(
            new TestId(document.uri, scope),
            scope,
            results
          );

          postMessageToWebView({
            kind: 'TestRunResults',
            value: { scope, reset_outputs, results },
          });
          void vscode.commands.executeCommand(
            'catala.testcase.reportResult',
            document.uri,
            scope,
            results
          );

          if (reset_outputs) {
            if (results.kind === 'Ok') {
              document.resetTestOutputs(scope, results.value.test_outputs);
            }
          }

          break;
        }
        case 'TestGenerateRequest': {
          const { scope_under_test, filename } = typed_msg.value;
          const results = await generate(
            scope_under_test,
            filename,
            false,
            true
          );
          if (results.kind === 'Results') {
            const newTest = results.value;

            const currentTests = document.parseResults;

            if (currentTests.kind === 'Results') {
              newTest[0] = renameIfNeeded(currentTests.value, newTest[0]);
              const updatedTests = [...currentTests.value, newTest[0]];

              document.scheduleChange(updatedTests, false);

              postUpdate({ kind: 'Results', value: updatedTests });
            }
          } else {
            vscode.window.showErrorMessage(
              `Failed to generate test: ${results.value}`
            );
          }
          break;
        }
        case 'RetargetRequest': {
          const results = await retargetBrokenTest(
            document.uri.fsPath,
            document.sourceText,
            typed_msg.value
          );
          if (typeof results === 'string') {
            vscode.window.showErrorMessage(results);
            break;
          }
          document.retarget(results);
          break;
        }
        case 'ReplaceOriginalRequest': {
          try {
            await document.replaceOriginal();
            // Only clears the dirty marker; the file is already written.
            await saveSpecificDocument(document.uri);
          } catch (err) {
            vscode.window.showErrorMessage(
              vscode.l10n.t(
                'Could not replace the original: {0}',
                err instanceof Error ? err.message : String(err)
              )
            );
          }
          break;
        }
        case 'OpenWorkingCopyRequest': {
          try {
            // The rebuild reads the original from disk.
            await saveSpecificDocument(document.uri);
            await document.openWorkingCopy();
          } catch (err) {
            vscode.window.showErrorMessage(
              vscode.l10n.t(
                'Could not open the working copy: {0}',
                err instanceof Error ? err.message : String(err)
              )
            );
          }
          break;
        }
        case 'DiscardWorkingCopyRequest': {
          // Beside a test that reads, unsaved edits must survive.
          const repairing = document.parseResults.kind === 'BrokenTest';
          try {
            await document.discardWorkingCopy();
            // Only clears the dirty marker; the reparse already happened.
            if (repairing)
              await vscode.commands.executeCommand(
                'workbench.action.files.revert'
              );
          } catch (err) {
            vscode.window.showErrorMessage(
              vscode.l10n.t(
                'Could not discard the working copy: {0}',
                err instanceof Error ? err.message : String(err)
              )
            );
          }
          break;
        }
        case 'RetryOpenRequest':
          // Sends the new reading to the page.
          await document.revert(new vscode.CancellationTokenSource().token);
          break;
        case 'OpenInTextEditor':
          vscode.commands.executeCommand(
            'vscode.openWith',
            document.uri,
            'default'
          );
          break;
        case 'OpenTestScopePicker': {
          let result = await testScopePicker(document);
          if (result.length > 0) {
            postUpdate({ kind: 'Results', value: result });
          }
          break;
        }
        case 'ConfirmRequest': {
          const { id, action } = typed_msg.value;

          let prompt: string;

          let detail: string | undefined;
          let buttons: Array<{
            title: string;
            action: 'Delete' | 'RunAnyway' | 'Reset' | 'Replace' | 'Discard';
          }>;
          let successAction:
            | 'Delete'
            | 'RunAnyway'
            | 'Reset'
            | 'Replace'
            | 'Discard';

          switch (action.kind) {
            case 'DeleteArrayElement':
              prompt = vscode.l10n.t('Delete this element?');
              buttons = [{ title: vscode.l10n.t('Delete'), action: 'Delete' }];
              successAction = 'Delete';
              break;
            case 'DeleteAssertion':
              prompt = vscode.l10n.t('Delete this assertion?');
              buttons = [{ title: vscode.l10n.t('Delete'), action: 'Delete' }];
              successAction = 'Delete';
              break;
            case 'RunTestWithUnsetValues':
              prompt = vscode.l10n.t(
                'This test contains one or more unset or invalid values. The run will likely fail. Do you want to run it anyway?'
              );
              buttons = [
                { title: vscode.l10n.t('Run anyway'), action: 'RunAnyway' },
              ];
              successAction = 'RunAnyway';
              break;
            case 'ResetContextVar':
              prompt = vscode.l10n.t(
                'Remove the override for this context variable? The current value will be lost.'
              );
              buttons = [{ title: vscode.l10n.t('Reset'), action: 'Reset' }];
              successAction = 'Reset';
              break;
            case 'ClearOptional':
              prompt = vscode.l10n.t(
                'Set this value back to Absent? Its current content will be lost.'
              );
              buttons = [{ title: vscode.l10n.t('Clear'), action: 'Reset' }];
              successAction = 'Reset';
              break;
            case 'ReplaceOriginalWithLosses': {
              const { dropped_assertions, unset_fields, dropped_tests } =
                action.value;
              const lines = [
                ...dropped_tests.map((t) =>
                  vscode.l10n.t(
                    'the test {0}: it could not be rebuilt against the scope',
                    t
                  )
                ),
                ...dropped_assertions.map((f) =>
                  vscode.l10n.t(
                    'the assertion on {0}: the rebuild has no expected value for it',
                    f
                  )
                ),
                ...unset_fields.map((f) =>
                  vscode.l10n.t(
                    'the value of {0}: still unset, written as impossible',
                    f
                  )
                ),
              ];
              prompt = vscode.l10n.t(
                'Replacing the original will lose what is listed below. Replace anyway?'
              );
              detail = lines.map((l) => `\u2022 ${l}`).join('\n');
              buttons = [
                { title: vscode.l10n.t('Replace anyway'), action: 'Replace' },
              ];
              successAction = 'Replace';
              break;
            }
            case 'DiscardWorkingCopy':
              prompt = vscode.l10n.t(
                'Discard the working copy? The rebuild so far will be lost. The original is not affected.'
              );
              buttons = [
                { title: vscode.l10n.t('Discard'), action: 'Discard' },
              ];
              successAction = 'Discard';
              break;
            default:
              assertUnreachable(action as never);
          }

          const confirmation = await vscode.window.showWarningMessage(
            prompt,
            { modal: true, detail },
            ...buttons
          );
          postMessageToWebView({
            kind: 'ConfirmResult',
            value: { id, confirmed: confirmation?.action === successAction },
          });
          break;
        }
        default:
          assertUnreachable(typed_msg);
      }
    });

    const changeSubscription = document.onDidChangeContent((_e) => {
      // update GUI
      postUpdate();
    });

    webviewPanel.onDidDispose(() => {
      // Any disposal code should go here
      // e.g. subscriptions to vs code 'system' events
      // (content change monitoring...)
      TestCaseEditorProvider.unregisterWebview(document.uri);
      following.dispose();
      changeSubscription.dispose();
    });
  }

  public static readonly viewType = 'catala.testCaseEditor';

  // Registry of open custom editor webviews to send messages to. The panel is
  // kept alongside `post` so an editor that is already open can be revealed --
  // messages alone cannot bring it to the front.
  private static webviews = new Map<
    string,
    {
      post: (msg: DownMessage) => void;
      panel: vscode.WebviewPanel | undefined;
      ready: boolean;
      queue: DownMessage[];
    }
  >();

  private static registerWebview(
    uri: vscode.Uri,
    post: (m: DownMessage) => void,
    panel: vscode.WebviewPanel
  ): void {
    const key = uri.toString();
    const existing = TestCaseEditorProvider.webviews.get(key);
    if (existing) {
      existing.post = post;
      existing.panel = panel;
      TestCaseEditorProvider.webviews.set(key, existing);
    } else {
      TestCaseEditorProvider.webviews.set(key, {
        post,
        panel,
        ready: false,
        queue: [],
      });
    }
  }

  public static isOpen(uri: vscode.Uri): boolean {
    return TestCaseEditorProvider.webviews.has(uri.toString());
  }

  private static unregisterWebview(uri: vscode.Uri): void {
    TestCaseEditorProvider.webviews.delete(uri.toString());
  }

  private static markReady(uri: vscode.Uri): void {
    const key = uri.toString();
    const entry = TestCaseEditorProvider.webviews.get(key);
    if (!entry) return;
    entry.ready = true;
    while (entry.queue.length) {
      const m = entry.queue.shift()!;
      entry.post(m);
    }
  }

  private static postOrQueue(uri: vscode.Uri, msg: DownMessage): boolean {
    const key = uri.toString();
    const entry = TestCaseEditorProvider.webviews.get(key);
    if (!entry) {
      // Create placeholder entry with the message queued; resolveCustomEditor will register later.
      TestCaseEditorProvider.webviews.set(key, {
        post: () => {},
        panel: undefined,
        ready: false,
        queue: [msg],
      });
      return false;
    }
    if (!entry.ready) {
      entry.queue.push(msg);
      return false;
    }
    entry.post(msg);
    return true;
  }

  public static async focusDataInput(
    uri: vscode.Uri,
    input_field: [string, TraceData]
  ): Promise<boolean> {
    const panel = TestCaseEditorProvider.webviews.get(uri.toString())?.panel;
    if (panel !== undefined) {
      // The editor is already open: `vscode.openWith` would leave the focus
      // where it is, and a webview that does not hold the focus cannot focus
      // one of its fields. Revealing the panel takes the focus, and passing no
      // column leaves the editor in the group the user put it in.
      if (panel.viewColumn == vscode.ViewColumn.Beside) {
        panel.reveal(vscode.ViewColumn.Beside, false);
      } else {
        panel.reveal(undefined, false);
      }
    } else {
      try {
        // Open the same file with the test case editor in a side-by-side
        // group, leaving the trace editor visible next to it.
        await vscode.commands.executeCommand(
          'vscode.openWith',
          uri,
          TestCaseEditorProvider.viewType,
          { viewColumn: vscode.ViewColumn.Beside }
        );
      } catch {
        return false;
      }
    }

    // Deliver immediately if ready, or queue until the webview signals Ready
    const delivered = TestCaseEditorProvider.postOrQueue(uri, {
      kind: 'FocusData',
      value: input_field,
    });
    logger.log(
      `Focus request for ${input_field[1].kind} ${input_field[1].value}: ` +
        `${panel !== undefined ? 'revealed the open editor' : 'opened the editor'}, ` +
        `${delivered ? 'message sent' : 'message queued'}`
    );
    return true;
  }

  public static async focusDiffInCustomEditor(
    uri: vscode.Uri,
    scope: string,
    results: TestRunResults
  ): Promise<boolean> {
    const config = vscode.workspace.getConfiguration('catala');
    const isEnabled = config.get<boolean>('enableCustomTestCaseEditor');
    if (!isEnabled) return false;

    try {
      await vscode.commands.executeCommand(
        'vscode.openWith',
        uri,
        TestCaseEditorProvider.viewType
      );
    } catch {
      return false;
    }

    // Deliver immediately if ready, or queue until the webview signals Ready.
    TestCaseEditorProvider.postOrQueue(uri, {
      kind: 'TestRunResults',
      value: { scope, reset_outputs: false, results },
    });
    return true;
  }

  public static updateOpenCustomEditorWithResults(
    uri: vscode.Uri,
    scope: string,
    results: TestRunResults
  ): boolean {
    const key = uri.toString();
    const entry = TestCaseEditorProvider.webviews.get(key);
    if (!entry) return false;

    const msg: DownMessage = {
      kind: 'TestRunResults',
      value: { scope, reset_outputs: false, results },
    };

    if (entry.ready) {
      entry.post(msg);
    } else {
      entry.queue.push(msg);
    }
    return true;
  }

  private getHtmlForWebview(webview: vscode.Webview, file: string): string {
    const scriptUri = webview.asWebviewUri(
      vscode.Uri.joinPath(this.context.extensionUri, 'dist', 'ui.js')
    );
    // vscode-elements' components look up this stylesheet by id to load the
    // Codicons font into their shadow DOM.
    const codiconsUri = webview.asWebviewUri(
      vscode.Uri.joinPath(
        this.context.extensionUri,
        'dist',
        this.codiconsCssPath
      )
    );

    return `
          <!DOCTYPE html>
          <html lang="en">
          <head>
              <meta charset="UTF-8">
              <meta name="viewport" content="width=device-width, initial-scale=1.0">
              <title>Test Case Editor</title>
              <link href="${codiconsUri}" id="vscode-codicon-stylesheet" rel="stylesheet" />
              <style>
                  body {
                      padding: 10px;
                  }
              </style>
          </head>
          <body>
              <div id="root"></div>
          </body>
          <script src="${scriptUri}"></script>
          <script>
            window.Ui.renderUi(
              ${JSON.stringify(writeWebviewSettings(this.settings.get()))},
              ${JSON.stringify(vscode.env.language)},
              ${JSON.stringify(fileLanguage(file)) ?? 'undefined'}
            );
          </script>
          </html>
      `;
  }
}

export function getLanguageFromUri(uri: vscode.Uri): string {
  const extension = path.extname(uri.path);
  const match = extension.match(/\.catala_(\w+)$/);
  if (match?.[1]) {
    return match[1];
  }
  throw new Error(`Unable to determine language from file name: ${uri}`);
}

export async function focusDiffInCustomEditor(
  uri: vscode.Uri,
  scope: string,
  results: TestRunResults
): Promise<boolean> {
  return TestCaseEditorProvider.focusDiffInCustomEditor(uri, scope, results);
}

export function isOpenInCustomEditor(uri: vscode.Uri): boolean {
  return TestCaseEditorProvider.isOpen(uri);
}

export async function updateOpenCustomEditorWithResults(
  uri: vscode.Uri,
  scope: string,
  results: TestRunResults
): Promise<boolean> {
  return TestCaseEditorProvider.updateOpenCustomEditorWithResults(
    uri,
    scope,
    results
  );
}

/**
 * Find the tab for a custom document
 * @param uri The URI of the custom document
 * @returns The tab for the custom document
 * @throws Error if no tab is found for the given URI
 */
function findCustomDocumentTab(uri: vscode.Uri): vscode.Tab {
  const tab = vscode.window.tabGroups.all
    .flatMap((group) => group.tabs)
    .find(
      (tab) =>
        tab.input instanceof vscode.TabInputCustom &&
        tab.input.uri.toString() === uri.toString()
    );

  if (!tab) {
    throw new Error(`No tab found for custom document: ${uri.toString()}`);
  }

  return tab;
}

/**
 * Save a specific custom document
 * @param uri The URI of the document to save
 */
async function saveSpecificDocument(uri: vscode.Uri): Promise<void> {
  // Verify the tab exists first
  findCustomDocumentTab(uri);

  // Now save the active document (since we clicked on the run button
  // we assume that the active document is the right one)
  await vscode.commands.executeCommand('workbench.action.files.save');
}
