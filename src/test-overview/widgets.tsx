import { type ReactElement } from 'react';
import { FormattedMessage, useIntl } from 'react-intl';

import { assertUnreachable } from '../shared/util';
import { isGui, testMacro } from './testUtils';
import { type TestMacro } from './types';
import { type Filter } from '../FilterPin';
import { type WebviewApi } from 'vscode-webview';
import { writeTestsUpMessage } from '../generated/catala_types';
import { HighlightText } from '../shared/Highlight';

export function SeparationLine(): ReactElement {
  return <div className="separation-line" />;
}

/**
 * The date of the last run of a test, in the conventions of the language of
 * VS Code: day, then time to the second.
 */
export function TestDate({ date }: { date: string }): ReactElement {
  const intl = useIntl();
  return (
    <>
      {intl.formatDate(date, {
        year: 'numeric',
        month: '2-digit',
        day: '2-digit',
        hour: '2-digit',
        minute: '2-digit',
        second: '2-digit',
      })}
    </>
  );
}

/**
 * Return the correct symbol depending on a state, usually the
 * given state comes from an object TestMacro.
 * The state is only conveyed by the shape and the color of the icon, so it is
 * also spelled out in a tooltip.
 */
export function TestStateIcon({
  loading,
  success,
}: {
  loading?: boolean;
  success?: boolean;
}): ReactElement {
  const intl = useIntl();
  const state = loading === true ? 'Loading' : testMacro(success);
  switch (state) {
    case 'Success':
      return (
        <span
          title={intl.formatMessage({
            id: 'generalTests.tooltip.stateSuccess',
            defaultMessage: 'Test réussi',
          })}
          className="test-state passed check-icon"
        >
          <span className="codicon codicon-check" />
          <FormattedMessage
            id="generalTests.state.passed"
            defaultMessage="Réussi"
          />
        </span>
      );
    case 'Failed':
      return (
        <span
          title={intl.formatMessage({
            id: 'generalTests.tooltip.stateFailed',
            defaultMessage: 'Test échoué',
          })}
          className="test-state failed"
        >
          <span className="codicon codicon-error" />
          <FormattedMessage
            id="generalTests.state.failed"
            defaultMessage="Échoué"
          />
        </span>
      );
    case 'Loading':
      return (
        <span
          title={intl.formatMessage({
            id: 'generalTests.tooltip.stateLoading',
            defaultMessage: 'Test en cours…',
          })}
          className="test-state"
        >
          <span className="codicon codicon-loading codicon-modifier-spin" />
          <FormattedMessage
            id="generalTests.state.running"
            defaultMessage="En cours…"
          />
        </span>
      );
    case 'Unknown':
      return (
        <span
          title={intl.formatMessage({
            id: 'generalTests.tooltip.stateUnknown',
            defaultMessage: 'Test jamais lancé',
          })}
          className="test-state"
        >
          <span className="codicon codicon-circle-outline" />
          <FormattedMessage
            id="generalTests.state.notRun"
            defaultMessage="Non lancé"
          />
        </span>
      );
    default:
      return assertUnreachable(state);
  }
}

/**
 * The tiles above the filters: how many tests there are, and how many of them
 * passed or failed on their last run. Counted on every test, whatever the
 * filters, so that a failure hidden by a filter still shows here.
 */
export function TestStats({ tests }: { tests: TestMacro[] }): ReactElement {
  const passed = tests.filter((t) => t.last_run?.success === true).length;
  const failed = tests.filter((t) => t.last_run?.success === false).length;
  return (
    <div className="test-stats">
      <div className="test-stat">
        <FormattedMessage
          id="generalTests.stats.total"
          defaultMessage="Total"
        />
        <b>{tests.length}</b>
      </div>
      <div className="test-stat passed">
        <FormattedMessage
          id="generalTests.stats.passed"
          defaultMessage="Réussis"
        />
        <b>{passed}</b>
      </div>
      <div className={`test-stat ${failed > 0 ? 'failed' : ''}`}>
        <FormattedMessage
          id="generalTests.stats.failed"
          defaultMessage="Échoués"
        />
        <b>{failed}</b>
      </div>
    </div>
  );
}

/**
 * The name of the test file, as a link that opens it: in the test editor for a
 * GUI test, in the text editor otherwise. The full path is shown on hover.
 */
export function TestPath({
  vscode,
  test,
  filters,
}: {
  vscode: WebviewApi<unknown>;
  test: TestMacro;
  filters: Filter[];
}): ReactElement {
  const displayed = test.relative_filename ?? test.filename;
  // `+ 1` keeps the separator on the directory side, and yields 0 (hence an
  // empty directory) when the path is a bare file name. Both separators are
  // looked for, since the fallback path is whatever the host reported.
  const cut =
    Math.max(displayed.lastIndexOf('/'), displayed.lastIndexOf('\\')) + 1;
  const name = displayed.slice(cut);
  const intl = useIntl();
  // The link is the only way to open the test: its tooltip tells which editor
  // it opens, then the full path.
  const opens = isGui(test)
    ? intl.formatMessage({ id: 'tooltip.openGui' })
    : intl.formatMessage({ id: 'generalTests.tooltip.openTextEditor' });
  return (
    <a
      href=""
      title={`${opens}\n${test.filename}`}
      onClick={(event) => {
        event.preventDefault();
        vscode.postMessage(
          writeTestsUpMessage(
            isGui(test)
              ? { kind: 'OpenInTestEditor', value: test.filename }
              : {
                  kind: 'OpenInTextEditor',
                  value: { value: test.filename },
                }
          )
        );
      }}
    >
      <HighlightText filters={filters} text={name} />
    </a>
  );
}

export function Loading({
  size,
}: {
  size: 'small' | 'medium' | 'large' | undefined;
}): ReactElement {
  const fontSize = size === 'small' ? '2em' : size === 'large' ? '6em' : '4em';
  return (
    <div
      style={{
        display: 'flex',
        margin: 'auto',
      }}
    >
      <span
        className="codicon codicon-loading codicon-modifier-spin"
        style={{
          fontSize,
          alignItems: 'center',
          justifyContent: 'center',
        }}
      />
    </div>
  );
}
