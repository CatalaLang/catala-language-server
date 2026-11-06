import * as vscode from 'vscode';
import { assertUnreachable } from '../shared/util';
import type {
  ParseResults,
  Test,
  TestGenerateResults,
  TestRunResults,
} from '../generated/catala_types';
import {
  type DownMessage,
  readUpMessage,
  writeDownMessage,
  writeWebviewSettings,
} from '../generated/catala_types';
import {
  runTestScope,
  generate,
  serializeInputs,
} from '../test-case-editor/testCaseCompilerInterop';
import type { SettingsSource } from '../extension/settingsStore';
import { fileLanguage } from '../shared/settings';

// This class contains the 'backend' part of the test case editor that
// sets up the UI, provide initial data and exchanges messages with the
// web view whose entry point is in `uiEntryPoint.ts`
export class ScopeInputController {
  context!: vscode.ExtensionContext;
  panel!: vscode.WebviewPanel;
  scope!: string;
  test!: Test;
  private following: vscode.Disposable = new vscode.Disposable(() => {});

  constructor(private readonly settings: SettingsSource) {}

  // We want to restrict shell -> webview messages to instances
  // of DownMessage
  postMessageToWebView(message: DownMessage): void {
    this.panel.webview.postMessage(writeDownMessage(message));
  }

  createWebview(
    context: vscode.ExtensionContext,
    file: string,
    scope: string
  ): void {
    this.context = context;
    this.panel = vscode.window.createWebviewPanel(
      'catala.scopeInputEditor',
      `Input for ${scope}`,
      vscode.ViewColumn.One,
      {
        enableScripts: true,
        retainContextWhenHidden: true,
      }
    );
    this.scope = scope;

    this.panel.webview.html = this.getHtmlForWebview(file);
    this.panel.onDidDispose(() => this.following.dispose());

    this.panel.webview.onDidReceiveMessage(async (message: unknown) => {
      const typed_msg = readUpMessage(message);
      switch (typed_msg.kind) {
        case 'Ready': {
          this.following.dispose();
          this.following = this.settings.follow(this.panel.webview);
          const generatedTest: TestGenerateResults = await generate(
            scope,
            file,
            true,
            false
          );
          if (generatedTest.kind == 'Error')
            throw new Error(
              `Error while trying to generate a scope: ${generatedTest.value}`
            );
          const value: ParseResults = {
            kind: 'Results',
            value: generatedTest.value,
          };
          this.postMessageToWebView({
            kind: 'Update',
            value: {
              results: value,
              working_copy_saved: null,
              original_reads: false,
            },
          });
          this.test = generatedTest.value[0];
          break;
        }
        case 'GuiEdit': {
          if (typed_msg.value.length > 0 && typed_msg.value[0].length > 0) {
            this.test = typed_msg.value[0][0];
          }
          break;
        }
        case 'TestRunRequest': {
          if (typed_msg.value.in_shell) {
            const result = await serializeInputs(this.test.test_inputs);
            if (result.kind == 'Ok')
              vscode.commands.executeCommand('catala.runScope', {
                uri: file,
                scope: this.scope,
                inputs: result.json,
              });
            else
              throw new Error(
                `Error on test scope run with inputs: ${result.message}`
              );
          } else if (typed_msg.value.debug) {
            const result = await serializeInputs(this.test.test_inputs);
            if (result.kind == 'Error') throw new Error(result.message);
            vscode.commands.executeCommand('catala.debugScope', {
              uri: file,
              scope: this.scope,
              inputs: result.json,
            });
          } else {
            const results: TestRunResults = await runTestScope(
              file,
              scope,
              false,
              this.test.test_inputs
            );
            this.postMessageToWebView({
              kind: 'TestRunResults',
              value: { scope, reset_outputs: false, results },
            });
          }
          break;
        }
        case 'ConfirmRequest': {
          this.postMessageToWebView({
            kind: 'ConfirmResult',
            value: { id: typed_msg.value.id, confirmed: true },
          });
          break;
        }
        case 'OpenInTextEditor':
          throw new Error(
            `Trying to open text editor in the "Run with..." editor`
          );
        case 'OpenTestScopePicker':
          throw new Error(`Trying to select scope in the "Run with..." editor`);
        case 'TestGenerateRequest':
          throw new Error(
            `Trying to generate scope in the "Run with..." editor`
          );
        case 'RetargetRequest':
          throw new Error(
            `Trying to retarget a test in the "Run with..." editor`
          );
        case 'ReplaceOriginalRequest':
        case 'DiscardWorkingCopyRequest':
          throw new Error(
            `Trying to finish a rebuild in the "Run with..." editor`
          );
        case 'OpenWorkingCopyRequest':
          throw new Error(
            `Trying to open a repair in the "Run with..." editor`
          );
        case 'RetryOpenRequest':
          throw new Error(
            `Trying to reopen a test in the "Run with..." editor`
          );
        default:
          assertUnreachable(typed_msg);
      }
    });
  }

  getHtmlForWebview(file: string): string {
    const scriptUri = this.panel.webview.asWebviewUri(
      vscode.Uri.joinPath(this.context.extensionUri, 'dist', 'ui.js')
    );

    return `
            <!DOCTYPE html>
            <html lang="en">
            <head>
                <meta charset="UTF-8">
                <meta name="viewport" content="width=device-width, initial-scale=1.0">
                <title>Test Case Editor</title>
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
              window.Ui.renderInputScopeUi(
                ${JSON.stringify(writeWebviewSettings(this.settings.get()))},
                ${JSON.stringify(vscode.env.language)},
                ${JSON.stringify(fileLanguage(file)) ?? 'undefined'},
                "${this.scope}"
              );
            </script>
            </html>
        `;
  }
}
