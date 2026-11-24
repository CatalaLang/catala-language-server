import {
  type CSSProperties,
  type MouseEvent,
  type ReactElement,
  type ReactNode,
  useContext,
  useEffect,
  useState,
} from 'react';
import { useIntl } from 'react-intl';
import { VscodeButton } from '@vscode-elements/react-elements';
import { getVsCodeApi } from '../shared/webviewApi';
import { HighlightText } from '../shared/Highlight';
import type { Filter } from '../FilterPin';
import type { TraceDownMessage, TraceUpMessage } from './messages';
import type { CodeLocation } from './traceUtils';
import { isAbsolutePath, posText, resolvePath } from './traceUtils';
import { CwdContext } from './traceContexts';

export function candidatePaths(cwd: string, file: string): string[] {
  const direct = resolvePath(cwd, file);
  if (isAbsolutePath(file)) {
    return [direct];
  }
  return [direct, resolvePath(cwd, `_build/${file}`)];
}

// -- Fetching the source lines ------------------------------------------------

type Extract = { file: string; text: string } | null;

const extractCache = new Map<string, Extract>();
const pendingExtracts = new Map<number, (extract: Extract) => void>();
let extractSeq = 0;
let extractListenerAttached = false;

function ensureExtractListener(): void {
  if (extractListenerAttached) {
    return;
  }
  extractListenerAttached = true;
  window.addEventListener('message', (event: MessageEvent): void => {
    const m = event.data as TraceDownMessage;
    if (m?.kind === 'extract') {
      const callback = pendingExtracts.get(m.id);
      if (callback) {
        pendingExtracts.delete(m.id);
        callback(
          m.text === null || m.file === undefined
            ? null
            : { file: m.file, text: m.text }
        );
      }
    }
  });
}

function fetchExtract(files: string[], line: number): Promise<Extract> {
  const key = `${files.join('\u0000')}:${line}`;
  const cached = extractCache.get(key);
  if (cached !== undefined) {
    return Promise.resolve(cached);
  }
  ensureExtractListener();
  const id = extractSeq++;
  return new Promise<Extract>((resolve) => {
    pendingExtracts.set(id, resolve);
    const message: TraceUpMessage = {
      kind: 'requestExtract',
      id,
      files,
      line,
    };
    getVsCodeApi().postMessage(message);
  }).then((result) => {
    extractCache.set(key, result);
    return result;
  });
}

// -- Rule headers --------------------------------------------------------------

// A rule's position starts at its condition, which can sit a few lines below
// `definition x under condition`: the header is recovered from the source.
const RULE_PREFIX_WORD = '(?:label|étiquette|etykieta|exception|wyjątek)';
const RULE_KEYWORD = '(?:definition|définition|definicja|rule|règle|zasada)';
const RULE_HEADER = new RegExp(
  `^\\s*(?:${RULE_PREFIX_WORD}\\s.*\\s)?${RULE_KEYWORD}(?:\\s|$)`
);
const RULE_PREFIX = new RegExp(`^\\s*${RULE_PREFIX_WORD}(?:\\s|$)`);
const HEADER_LOOKBACK = 4;

/** How many of the lines [above] the snippet, nearest last, start its rule. */
function headerLines(above: string[], first: string): number {
  let top = above.length;
  if (!RULE_HEADER.test(first)) {
    top--;
    while (
      top >= 0 &&
      above[top].trim() !== '' &&
      !RULE_HEADER.test(above[top])
    )
      top--;
    if (top < 0 || above[top].trim() === '') return 0;
  }
  while (top > 0 && RULE_PREFIX.test(above[top - 1])) top--;
  return above.length - top;
}

// -- Cutting the snippet to its columns ---------------------------------------

/** The [lines] of a snippet, its last one being [pos.end.line], cut to the
    columns of [pos] (counted from 1, the end one excluded): what comes before
    the start is blanked rather than removed, so that the next lines stay
    aligned, then the indentation the lines share is replaced by one space.
    Without [cutStart], the first line is kept whole. */
function cutToColumns(
  lines: string[],
  pos: CodeLocation,
  cutStart: boolean
): string[] {
  const last = lines.length - 1;
  const cut = lines.map((line, i) => {
    let text = line;
    if (i === last && pos.end.character > 0) {
      text = text.slice(0, pos.end.character - 1);
    }
    if (i === 0 && cutStart && pos.start.character > 0) {
      const from = Math.min(pos.start.character - 1, text.length);
      text = ' '.repeat(from) + text.slice(from);
    }
    return text;
  });
  // The indentation the lines share, blank lines aside: it is removed below.
  const indent = Math.min(
    ...cut
      .filter((l) => l.trim() !== '')
      .map((l) => l.length - l.trimStart().length)
  );
  const dedented = Number.isFinite(indent)
    ? cut.map((l) => l.slice(indent))
    : cut;
  // One space before each line, added once the indentation is removed: taking
  // it from the indentation could cut the code of a line that has none.
  return dedented.map((l) => ` ${l}`);
}

// -- Components ----------------------------------------------------------------

function SnippetBlock({
  pos,
  file,
  children,
}: {
  pos: CodeLocation;
  file: string;
  children: ReactNode;
}): ReactElement {
  const intl = useIntl();
  const openLocation = (e: MouseEvent): void => {
    e.stopPropagation();
    const message: TraceUpMessage = {
      kind: 'openLocation',
      files: [file],
      start: pos.start,
      end: pos.end,
    };
    getVsCodeApi().postMessage(message);
  };
  const label = intl.formatMessage(
    { id: 'trace.openLocation' },
    { target: posText(pos) }
  );
  return (
    <div style={snippetStyle}>
      <pre style={sourceStyle}>{children}</pre>
      <VscodeButton
        icon="go-to-file"
        iconOnly
        style={openButtonStyle}
        onClick={openLocation}
        title={label}
        aria-label={label}
      />
    </div>
  );
}

/** The code at [pos], cut to its columns, and the file it was found in:
    undefined while it is fetched, null when it is not found or without
    [pos]. */
export function useSnippet(
  pos: CodeLocation | undefined,
  withRuleHeader = false
): { file: string; text: string } | null | undefined {
  const cwd = useContext(CwdContext);
  const startLine = pos?.start.line ?? 0;
  const endLine = Math.max(startLine, pos?.end.line ?? 0);
  const firstLine = withRuleHeader
    ? Math.max(1, startLine - HEADER_LOOKBACK)
    : startLine;
  const [extracts, setExtracts] = useState<Extract[] | null>(null);
  // The callers build [pos] anew at each render: the fetch depends on what it
  // locates, not on the object.
  const key = pos === undefined ? '' : `${pos.file}:${firstLine}-${endLine}`;
  useEffect(() => {
    setExtracts(null);
    if (pos === undefined) return;
    let cancelled = false;
    const nums: number[] = [];
    for (let l = firstLine; l <= endLine; l++) nums.push(l);
    void Promise.all(
      nums.map((l) => fetchExtract(candidatePaths(cwd, pos.file), l))
    ).then((found) => {
      if (!cancelled) setExtracts(found);
    });
    return (): void => {
      cancelled = true;
    };
  }, [cwd, key]);

  if (pos === undefined) return null;
  if (extracts === null) return undefined;
  const above = extracts
    .slice(0, startLine - firstLine)
    .map((e) => e?.text ?? '');
  const body = extracts.slice(startLine - firstLine);
  const file = body.find((e) => e !== null)?.file;
  if (file === undefined) return null;
  const lines = body.map((e) => e?.text ?? '');
  const header = above.slice(above.length - headerLines(above, lines[0]));
  // A rule header, above or on the first line, is shown whole.
  const cutStart =
    header.length === 0 && !(withRuleHeader && RULE_HEADER.test(lines[0]));
  const text = cutToColumns([...header, ...lines], pos, cutStart).join('\n');
  return { file, text };
}

// The longest code shown in the row of a node, rather than behind a pill.
const INLINE_CODE_MAX = 20;

/** The code of a snippet, when it is short enough to be shown in the row of
    its node: on one line, of at most INLINE_CODE_MAX characters. */
export function inlineCode(text: string): string | undefined {
  const code = text.trim();
  return code !== '' &&
    !code.includes('\n') &&
    (code.length <= INLINE_CODE_MAX || !code.includes(' '))
    ? code
    : undefined;
}

export function LocationSnippet({
  pos,
  filters,
  withRuleHeader = false,
}: {
  pos: CodeLocation;
  filters: Filter[];
  withRuleHeader?: boolean;
}): ReactElement | null {
  const snippet = useSnippet(pos, withRuleHeader);
  if (!snippet) {
    return null;
  }
  return (
    <SnippetBlock pos={pos} file={snippet.file}>
      <HighlightText filters={filters} text={snippet.text} />
    </SnippetBlock>
  );
}

// -- Styles --------------------------------------------------------------------

const snippetStyle: CSSProperties = {
  display: 'inline-block',
  position: 'relative',
  margin: '2px 0 4px 22px',
};

// The open button (at least 26×24 px, placed 2 px from the top and 8 px from
// the right) must fit in the code: the code leaves room on its right for it,
// and is at least as high, even on a single line.
const sourceStyle: CSSProperties = {
  margin: 0,
  padding: '2px 42px 2px 6px',
  minHeight: 30,
  boxSizing: 'border-box',
  background:
    'var(--vscode-textCodeBlock-background, var(--vscode-editor-background))',
  border: '1px solid var(--vscode-panel-border, transparent)',
  borderRadius: 2,
  overflowX: 'auto',
  whiteSpace: 'pre',
  userSelect: 'text',
  fontFamily: 'var(--vscode-editor-font-family, monospace)',
};

// Placed over the corner of the code.
const openButtonStyle: CSSProperties = {
  position: 'absolute',
  top: 2,
  right: 8,
};
