import {
  Fragment,
  useEffect,
  useLayoutEffect,
  useRef,
  useState,
  type ReactElement,
} from 'react';
import { FormattedMessage } from 'react-intl';

import { RunIcon } from './buttons';
import {
  hasDuplicateTitle,
  hasFailure,
  testDescription,
  testingScope,
  testTitle,
} from './testUtils';
import type { CardGridArg, TestItemArg, TestMacro } from './types';
import {
  DuplicateTitleWarning,
  TestDate,
  TestPath,
  TestStateIcon,
} from './widgets';
import { HighlightText } from '../shared/Highlight';

/**
 * This function tells if the rendered span overflows or not,
 * it's useful to know if we want to display an icon to expand or not the view
 * @param event represent the current span
 * @returns if the span overflow
 */
function isOverflowActive(event: HTMLSpanElement): boolean {
  return (
    event.offsetHeight < event.scrollHeight ||
    event.offsetWidth < event.scrollWidth
  );
}

/**
 * The component to represent a Line in the table representation of the tests,
 * it has some logic due to the description that can overflow
 */
function TestLine({
  vscode,
  test,
  filters,
  onRun,
  duplicateTitle,
}: TestItemArg): ReactElement {
  // This textRef is used on the description span, it will be set when
  // the span is rendered so that we can know if the span overflows or not
  const textRef = useRef<HTMLSpanElement>(null);
  const [overflowActive, setOverflowActive] = useState(false);
  // Tells if the description span is expanded or not if it is change some class
  // and change the icon next to the text
  let [expanded, setExpanded] = useState<boolean>(false);

  const description = testDescription(test);

  // A new description invalidates the previous expansion state
  useEffect(() => setExpanded(false), [description]);

  // Set the overflow active if the currently rendered span overflows.
  // This has to be re-measured every time the text changes (hence the
  // `description` dependency: the ref object itself never changes identity, so
  // depending on it would only ever run this once) and every time the column is
  // resized (hence the ResizeObserver).
  // While expanded the clamping class is removed, so a measure would always
  // report "no overflow": skip it and keep the last known value.
  useLayoutEffect(() => {
    const span = textRef.current;
    if (span == null || expanded) {
      return;
    }

    const measure = (): void => setOverflowActive(isOverflowActive(span));
    measure();

    const observer = new ResizeObserver(measure);
    observer.observe(span);
    return (): void => observer.disconnect();
  }, [description, expanded]);

  return (
    <tr>
      <th className="path-column">
        <TestPath vscode={vscode} test={test} filters={filters} />
      </th>
      <td className="title-column">
        <div className="test-title-row">
          <span>
            <HighlightText text={testTitle(test)} filters={filters} />
          </span>
          {duplicateTitle && <DuplicateTitleWarning />}
        </div>
      </td>
      <td className="scope-column">
        <HighlightText filters={filters} text={testingScope(test)} />
      </td>
      <td
        className={`description-column ${overflowActive ? 'expandable' : ''}`}
        onClick={(event) => {
          if (overflowActive) {
            let selection = window.getSelection()?.toString();
            if (selection == undefined || selection.length == 0) {
              event.preventDefault();
              setExpanded((oldExpanded) => !oldExpanded);
            }
          }
        }}
      >
        <span
          ref={textRef}
          className={`test-descr ${expanded ? 'text' : 'test-descr-hidden'}`}
        >
          <HighlightText filters={filters} text={description} />
        </span>
        {overflowActive && (
          <span
            className={`codicon codicon-fold-${expanded ? 'up' : 'down'}`}
          />
        )}
      </td>
      <td className="date-column">
        {test.last_run !== undefined ? (
          <TestDate date={test.last_run.date} />
        ) : (
          <FormattedMessage
            id="generalTests.neverRun"
            defaultMessage="Jamais lancé"
          />
        )}
      </td>
      <td className="state-column">
        <TestStateIcon
          loading={test.loading}
          success={test.last_run?.success}
        />
      </td>
      <td className="run-column">
        <RunIcon className="run-icon" onRun={() => onRun(test.test_id)} />
      </td>
    </tr>
  );
}

function HeaderLine(): ReactElement {
  return (
    <thead>
      <tr>
        <th className="path-column">
          <FormattedMessage
            id="generalTests.header.file"
            defaultMessage="Fichier"
          />
        </th>
        <td className="title-column">
          <FormattedMessage
            id="generalTests.header.title"
            defaultMessage="Titre"
          />
        </td>
        <td className="scope-column">
          <FormattedMessage
            id="generalTests.header.scope"
            defaultMessage="Champ d'application"
          />
        </td>
        <td className="description-column">
          <FormattedMessage
            id="generalTests.header.description"
            defaultMessage="Description"
          />
        </td>
        <td className="date-column">
          <FormattedMessage
            id="generalTests.header.lastTestDate"
            defaultMessage="Date du dernier test"
          />
        </td>
        <td className="state-column">
          <FormattedMessage
            id="generalTests.header.testResult"
            defaultMessage="Résultat"
          />
        </td>
        <td className="run-column">
          <RunIcon onRun={() => {}} />
        </td>
      </tr>
    </thead>
  );
}

export function TestList({
  vscode,
  onRun,
  tests,
  filteredScope,
  filters,
  duplicateTitles,
}: CardGridArg): ReactElement {
  let map = new Map<string, TestMacro[]>();
  let not_gui: TestMacro[] = [];
  let gui: TestMacro[] = [];
  for (let index = 0; index < tests.length; index++) {
    const element = tests[index];
    if (element.test.kind == 'GUI') {
      gui.push(element);
      let scope = element.test.value.scope_tested;
      let scopeTests = map.get(scope) ?? [];
      scopeTests.push(element);
      map.set(scope, scopeTests);
    } else {
      not_gui.push(element);
    }
  }

  let allTests: [string, TestMacro[]][] = [];
  if (filteredScope.length == 0) {
    // Everything ends up in a single table, so grouping by scope on the way
    // there would only shuffle it: `tests` arrives with the failures already
    // hoisted to the front, and that is the order to keep.
    allTests = [['Tests', gui]];
  } else {
    // One table per scope. Failures already lead inside each group — the
    // grouping above preserves the order they came in — but the groups
    // themselves have to be reordered, otherwise a failing scope can sit below
    // several passing ones. The sort is stable, so scopes that are alike keep
    // their relative order.
    allTests = [...map.entries()].sort(
      ([, a], [, b]) => Number(hasFailure(b)) - Number(hasFailure(a))
    );
  }
  return (
    <>
      {allTests.map(([testedScope, tests]) => {
        return (
          <Fragment key={testedScope}>
            <h1>{testedScope}</h1>
            <table className="test-list">
              <HeaderLine />
              <tbody>
                {tests.map((test) => (
                  <TestLine
                    key={test.test_id}
                    vscode={vscode}
                    test={test}
                    onRun={onRun}
                    filters={filters}
                    duplicateTitle={hasDuplicateTitle(test, duplicateTitles)}
                  />
                ))}
              </tbody>
            </table>
          </Fragment>
        );
      })}
      {not_gui.length > 0 ? (
        <>
          <h1>
            <FormattedMessage
              id="generalTests.otherTests"
              defaultMessage="Other tests"
            />
          </h1>
          <table className="test-list">
            <HeaderLine />
            <tbody>
              {not_gui.map((test) => {
                return (
                  <TestLine
                    key={test.test_id}
                    vscode={vscode}
                    test={test}
                    onRun={onRun}
                    filters={filters}
                    duplicateTitle={hasDuplicateTitle(test, duplicateTitles)}
                  />
                );
              })}
            </tbody>
          </table>
        </>
      ) : null}
    </>
  );
}
