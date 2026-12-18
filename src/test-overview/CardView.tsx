import { Fragment, type ReactElement } from 'react';
import { FormattedMessage, useIntl } from 'react-intl';

import { RunIcon } from './buttons';
import {
  hasDuplicateTitle,
  testDescription,
  testingScope,
  testTitle,
} from './testUtils';
import type { CardGridArg, TestItemArg, TestMacro } from './types';
import {
  DuplicateTitleWarning,
  SeparationLine,
  TestDate,
  TestPath,
  TestStateIcon,
} from './widgets';
import { HighlightText } from '../shared/Highlight';

/**
 * This is the component used in the Grid representation of the list of tests.
 * It has some logic on wether the test is a Catala Testcase test or not but it's
 * mostly items with css to render them poperly
 *
 */
function TestItem({
  vscode,
  test,
  filters,
  onRun,
  duplicateTitle,
}: TestItemArg): ReactElement {
  const intl = useIntl();
  return (
    <div className="test-item">
      <div className="test-item-header">
        <div className="test-title-row">
          <b
            className="test-title"
            title={intl.formatMessage({
              id: 'generalTests.header.title',
              defaultMessage: 'Titre',
            })}
          >
            <HighlightText filters={filters} text={testTitle(test)} />
          </b>
          {duplicateTitle && <DuplicateTitleWarning />}
        </div>
        <TestStateIcon
          loading={test.loading}
          success={test.last_run?.success}
        />
        <span className="test-file">
          <TestPath vscode={vscode} test={test} filters={filters} />
        </span>
      </div>
      <span className="test-descr" title={testDescription(test)}>
        <HighlightText filters={filters} text={testDescription(test)} />
      </span>
      <SeparationLine />
      <div className="footer">
        <span
          className="test-date"
          title={intl.formatMessage({
            id: 'generalTests.header.lastTestDate',
            defaultMessage: 'Date du dernier test',
          })}
        >
          <span className="codicon codicon-history" />
          {test.last_run !== undefined ? (
            <FormattedMessage
              id="generalTests.testedOn"
              defaultMessage="Testé le {date}"
              values={{ date: <TestDate date={test.last_run.date} /> }}
            />
          ) : (
            <FormattedMessage
              id="generalTests.neverRun"
              defaultMessage="Jamais lancé"
            />
          )}
        </span>
        <RunIcon className="run-icon" onRun={() => onRun(test.test_id)} />
      </div>
    </div>
  );
}

export function CardGrid({
  vscode,
  tests,
  filteredScope,
  onRun,
  filters,
  duplicateTitles,
}: CardGridArg): ReactElement {
  let gridTests = new Map<string, TestMacro[]>();
  if (filteredScope.length != 0) {
    for (let index = 0; index < tests.length; index++) {
      const elt = tests[index];
      let scopeFiltered = testingScope(elt);
      let scopeTested = gridTests.get(scopeFiltered) ?? [];
      scopeTested.push(elt);
      gridTests.set(scopeFiltered, scopeTested);
    }
    return (
      <div className="scope-grid">
        {Array.from(gridTests.entries()).map(([scope, tests]) => (
          <Fragment key={scope}>
            <div>
              <h2 style={{ overflowWrap: 'anywhere' }}>{scope}</h2>
              <h3>
                <FormattedMessage
                  id="generalTests.associatedTests"
                  defaultMessage="{count} tests associés"
                  values={{ count: tests.length }}
                />
              </h3>
            </div>
            <div className="card-grid scoped">
              {tests.map((elt) => (
                <div key={elt.test_id} className="card-cell">
                  <TestItem
                    vscode={vscode}
                    test={elt}
                    onRun={onRun}
                    filters={filters}
                    duplicateTitle={hasDuplicateTitle(elt, duplicateTitles)}
                  />
                </div>
              ))}
            </div>
          </Fragment>
        ))}
      </div>
    );
  } else {
    return (
      <div className="card-grid">
        {tests.map((elt) => (
          <div key={elt.test_id} className="card-cell">
            <TestItem
              vscode={vscode}
              test={elt}
              onRun={onRun}
              filters={filters}
              duplicateTitle={hasDuplicateTitle(elt, duplicateTitles)}
            />
          </div>
        ))}
      </div>
    );
  }
}
