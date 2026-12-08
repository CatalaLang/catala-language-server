import { useMemo, useState, type ReactElement } from 'react';
import { FormattedMessage, useIntl } from 'react-intl';

import { type WebviewApi } from 'vscode-webview';

import { AddNewTest, RunAllTests } from './buttons';
import type { Filter } from '../FilterPin';
import { FilterPanel } from './Filter';
import {
  duplicateTitles,
  matchFilter,
  matchState,
  noFilter,
  type StateFilter,
} from './testUtils';
import { TestsGrid } from './TestsView';
import { useTests } from './useTests';
import { Loading, TestStats } from './widgets';

type TestOverviewArg = {
  vscode: WebviewApi<unknown>;
};

export default function TestOverview({
  vscode,
}: TestOverviewArg): ReactElement {
  const intl = useIntl();
  const [filters, setFilters] = useState<Filter[]>([]);
  // The text being typed in the search box: it filters as an include pin
  // until Enter makes it one.
  const [search, setSearch] = useState<string>('');
  const [filterScope, setFilterScope] = useState<string[]>([]);
  const [filterGui, setFilterGui] = useState<boolean>(true);
  const [filterState, setFilterState] = useState<StateFilter>('all');
  const [grid, setGrid] = useState<boolean>(true);
  const { tests, reload, onRun, runTests, refresh } = useTests(vscode);

  const typed = search.trim();
  const activeFilters: Filter[] =
    typed == '' ? filters : [...filters, { filter: typed, option: 'include' }];
  const filteredTestsWoState = tests?.filter((test) =>
    matchFilter(test, activeFilters, filterScope, filterGui)
  );

  // Counted on every test, not only on the shown ones: a test hidden by a
  // filter still shares its title.
  const duplicates = useMemo(
    () => (tests === undefined ? new Set<string>() : duplicateTitles(tests)),
    [tests]
  );

  const scopeTests = tests?.filter(
    (test) =>
      matchFilter(test, activeFilters, [], filterGui) &&
      matchState(test, filterState)
  );
  // The user's scope selection is set aside during the tutorial, so that the
  // sample looks the same for everyone.

  const filteredTests = filteredTestsWoState?.filter((test) =>
    matchState(test, filterState)
  );

  return (
    <div className="test-overview">
      <div className="test-overview-header">
        <div>
          <FormattedMessage
            id="generalTests.title"
            defaultMessage="Ensemble des tests"
            children={(msg) => <h1>{msg}</h1>}
          />
          {tests !== undefined && filteredTests !== undefined && (
            <span className="tests-shown">
              <FormattedMessage
                id="generalTests.shown"
                defaultMessage="{shown} tests affichés sur {total}"
                values={{ shown: filteredTests.length, total: tests.length }}
              />
            </span>
          )}
        </div>
        <div className="tests-button">
          <AddNewTest vscode={vscode} />
          <RunAllTests
            onRun={() =>
              runTests(
                noFilter(activeFilters, filterScope, filterGui) &&
                  filterState === 'all'
                  ? 'all'
                  : filteredTests
              )
            }
          />{' '}
        </div>
      </div>
      {tests !== undefined && (
        <TestStats
          tests={filteredTestsWoState ?? []}
          selected={filterState}
          onSelect={setFilterState}
        />
      )}
      <FilterPanel
        scopeTests={scopeTests}
        setFilterScope={setFilterScope}
        filterScope={filterScope}
        filterGui={filterGui}
        setFilterGui={setFilterGui}
        filters={filters}
        setFilters={setFilters}
        search={search}
        setSearch={setSearch}
        onReset={() => setFilterState('all')}
      >
        <div className="select-test-print">
          <FormattedMessage
            id="generalTests.display"
            defaultMessage="Affichage :"
            children={(msg) => <h3>{msg}</h3>}
          />
          <div className="display-mode">
            <div
              className={`pp-button ${grid ? 'selected' : ''}`}
              title={intl.formatMessage({
                id: 'generalTests.tooltip.displayCard',
                defaultMessage: 'Afficher les tests sous forme de cartes',
              })}
              onClick={(event) => {
                event.preventDefault();
                setGrid((_) => true);
              }}
            >
              <span className="codicon codicon-layout" />
              <span>
                <FormattedMessage
                  id="generalTests.card"
                  defaultMessage="Carte"
                />
              </span>
            </div>
            <div
              className={`pp-button ${grid ? '' : 'selected'}`}
              title={intl.formatMessage({
                id: 'generalTests.tooltip.displayList',
                defaultMessage: 'Afficher les tests sous forme de liste',
              })}
              onClick={(event) => {
                event.preventDefault();
                setGrid((_) => false);
              }}
            >
              <span className="codicon codicon-list-unordered" />
              <span>
                <FormattedMessage
                  id="generalTests.list"
                  defaultMessage="Liste"
                />
              </span>
            </div>
          </div>
          <div
            className="refresh-box"
            title={intl.formatMessage(
              reload
                ? {
                    id: 'generalTests.tooltip.reloading',
                    defaultMessage: 'Rechargement en cours…',
                  }
                : {
                    id: 'generalTests.tooltip.reload',
                    defaultMessage: 'Recharger la liste des tests',
                  }
            )}
            onClick={(event) => {
              event.preventDefault();
              refresh();
            }}
          >
            <span
              className={`refresh codicon ${reload ? 'codicon-loading codicon-modifier-spin' : 'codicon-refresh'}`}
            />
          </div>
        </div>
      </FilterPanel>
      {filteredTests === undefined ? (
        <Loading size="medium" />
      ) : (
        <TestsGrid
          vscode={vscode}
          filtered={filteredTests}
          grid={grid}
          filterScope={filterScope}
          filters={activeFilters}
          onRun={onRun}
          duplicateTitles={duplicates}
        />
      )}
    </div>
  );
}
