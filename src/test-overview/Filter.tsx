import { type ReactElement, type ReactNode } from 'react';
import { FormattedMessage, useIntl } from 'react-intl';

import { VscodeTextfield } from '@vscode-elements/react-elements';
import { FilterPins, type Filter } from '../FilterPin';
import { scopesFromTests } from './testUtils';
import type { TestMacro } from './types';
import { Loading } from './widgets';

/**
 * Type to build the Filter component with filter on Scope, on description and
 * wether the test is a Catala Test Case editor generated test
 */
type FilterArg = {
  // The tests whose scopes are offered as scope filters: filtered by the
  // search and the GUI checkbox, so that only the scopes still reachable show.
  // The state picked on a tile is left out: the scopes stay put when it changes.
  scopeTests: TestMacro[] | undefined;
  filters: Filter[];
  filterScope: string[];
  setFilterScope: React.Dispatch<React.SetStateAction<string[]>>;
  setFilters: React.Dispatch<React.SetStateAction<Filter[]>>;
  // The text being typed: it filters as is, and becomes a pin on Enter.
  search: string;
  setSearch: React.Dispatch<React.SetStateAction<string>>;
  filterGui: boolean;
  setFilterGui: React.Dispatch<React.SetStateAction<boolean>>;
  // The display controls, laid out on the last row of the panel
  children?: ReactNode;
  // Called when the filters are reset, for the filters kept outside the panel
  onReset?: () => void;
};

type ScopeFilterArg = {
  tests: TestMacro[] | undefined;
  filterScope: string[];
  setFilterScope: React.Dispatch<React.SetStateAction<string[]>>;
};

function ScopeFilter({
  tests,
  filterScope,
  setFilterScope,
}: ScopeFilterArg): ReactElement {
  const intl = useIntl();
  let filteredScope = scopesFromTests(tests ?? []);
  return (
    <div className="pins">
      <div className="pins-list">
        {filteredScope.length == 0 ? (
          <span className="no-scope">
            <FormattedMessage
              id="generalTests.noScopeFound"
              defaultMessage="Aucun Champ d'application trouvé"
            />
          </span>
        ) : (
          Array.from(filteredScope).map((scope, index) => (
            <span
              key={index}
              title={intl.formatMessage(
                {
                  id: 'generalTests.tooltip.filterScope',
                  defaultMessage:
                    'Filtrer les tests selon le champ d\'application "{scope}"',
                },
                { scope }
              )}
              onClick={(event) => {
                event.preventDefault();
                setFilterScope((previous) => {
                  let length = previous.length;
                  let newScopes = previous.filter((value) => value != scope);
                  if (newScopes.length == length) {
                    newScopes.push(scope);
                  }
                  return newScopes;
                });
              }}
              className={`scope-title ${filterScope.includes(scope) ? 'selected-filter' : ''}`}
            >
              {scope}
            </span>
          ))
        )}
      </div>
    </div>
  );
}

export function FilterPanel({
  scopeTests,
  filters,
  filterScope,
  setFilterScope,
  setFilters,
  search,
  setSearch,
  filterGui,
  setFilterGui,
  children,
  onReset,
}: FilterArg): ReactElement {
  const intl = useIntl();
  // Restore the default state: GUI-only checkbox checked, no scope selected,
  // no pin, nothing typed, and whatever `onReset` clears outside the panel.
  const resetFilters = (): void => {
    setFilterGui(true);
    setFilterScope([]);
    setFilters([]);
    setSearch('');
    onReset?.();
  };

  // Turn the typed text into an `include` pin, unless it is blank. A text
  // already pinned is made an `include` pin again, whatever its option was.
  const addFilter = (): void => {
    const toAdd = search.trim();
    setSearch('');
    if (toAdd == '') {
      return;
    }
    setFilters((pins) =>
      pins.some((pin) => pin.filter == toAdd)
        ? pins.map((pin) =>
            pin.filter == toAdd ? { filter: toAdd, option: 'include' } : pin
          )
        : [...pins, { filter: toAdd, option: 'include' }]
    );
  };

  return (
    <div className="box-filter">
      <div className="filter-title">
        <h2>
          <FormattedMessage
            id="generalTests.filters"
            defaultMessage="Filtres"
          />
        </h2>
        <span
          className="vscode-button reset-filters"
          onClick={(event) => {
            event.preventDefault();
            resetFilters();
          }}
        >
          <span className="codicon codicon-clear-all" />
          <FormattedMessage
            id="generalTests.resetFilters"
            defaultMessage="Réinitialiser les filtres"
          />
        </span>
      </div>
      {scopeTests === undefined ? (
        <Loading size="small" />
      ) : (
        <>
          <div className="filter-gui">
            <input
              type="checkbox"
              checked={filterGui}
              onChange={(event) => setFilterGui(event.target.checked)}
            />
            <FormattedMessage
              id="generalTests.guiOnly"
              defaultMessage="Tests GUI uniquement"
            />
          </div>
          <ScopeFilter
            tests={scopeTests}
            filterScope={filterScope}
            setFilterScope={setFilterScope}
          />
          <div className="filter-search">
            {/* The tutorial targets this wrapper rather than the field: the
                field is zoomed, which throws off the measures the spotlight
                is drawn from. */}
            <VscodeTextfield
              className="search-bar"
              value={search}
              placeholder={intl.formatMessage({
                id: 'generalTests.searchPlaceholder',
                defaultMessage: 'Rechercher un test… (Entrée pour épingler)',
              })}
              onKeyDown={(e) => {
                if (e.key === 'Enter') {
                  e.preventDefault();
                  addFilter();
                }
              }}
              onInput={(e) => {
                const value = (e.target as HTMLInputElement).value;
                setSearch(value);
              }}
            >
              <span className="codicon codicon-search" slot="content-before" />
              <span
                className="codicon codicon-save"
                slot="content-after"
                style={{ cursor: 'pointer' }}
                title={intl.formatMessage({
                  id: 'generalTests.tooltip.addFilter',
                  defaultMessage: 'Ajouter ce filtre',
                })}
                onClick={(event) => {
                  event.preventDefault();
                  addFilter();
                }}
              />
            </VscodeTextfield>
            <FilterPins filters={filters} setFilters={setFilters} />
          </div>
        </>
      )}
      {children}
    </div>
  );
}
