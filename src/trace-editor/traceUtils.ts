import type { JsonValue } from '../shared/util_client';
import type {
  DependencyGraph,
  DependencyGraphs,
  DependencyPos,
  RuntimeValueRaw,
  RuntimeValue,
  ScopeDef,
  TestInputs,
  TestOutputs,
} from '../generated/catala_types';
import {
  readRuntimeValue,
  readScopeDef,
  readTestInputs,
  readTestOutputs,
} from '../generated/catala_types';
import type { IntlShape } from 'react-intl';
import type { Filter, FilterKind } from '../FilterPin';

export type CodeLocation = {
  file: string;
  start: { line: number; character: number };
  end: { line: number; character: number };
  law_headings?: string[];
};

export type TraceKind = { kind: string; decl_pos?: CodeLocation } & Record<
  string,
  JsonValue
>;

export type TraceValue =
  | { kind: 'absent' }
  | { kind: 'bool'; value: boolean }
  | { kind: 'integer'; value: number }
  | { kind: 'decimal'; value: number }
  | { kind: 'money'; value: string }
  | { kind: 'date'; value: { year: number; month: number; day: number } }
  | {
      kind: 'duration';
      value: { years: number; months: number; days: number };
    }
  | { kind: 'enum'; ctor: string; value?: TraceValue }
  | { kind: 'struct'; fields: Record<string, TraceValue> }
  | { kind: 'array'; values: [TraceValue, string | undefined][] };

export type TraceElement = {
  element: TraceKind;
  pos?: CodeLocation;
  value?: TraceValue;
  trace?: TraceElement[];
  codeSpan?: CodeLocation;
};

export type TraceVariable =
  | { kind: 'value'; name: string; value?: TraceValue }
  | {
      kind: 'step';
      name: string;
      variables: TraceVariable[];
      value?: TraceValue;
      index?: number;
      source?: TraceElement;
    };

export type TraceTest = {
  testing_scope: string;
  tested_scope: ScopeDef;
  test_inputs: TestInputs;
  test_outputs: TestOutputs;
  variables: Map<string, TraceValue | null>;
  description: string;
  title: string;
};

const OPTIONAL_PRESENT = new Set(['Present', 'Présent', 'Obecny']);
const OPTIONAL_ABSENT = new Set(['Absent', 'Nieobecny']);

function traceValueFromJson(value: JsonValue): TraceValue | undefined {
  if (typeof value === 'boolean') {
    return { kind: 'bool', value };
  }
  if (typeof value === 'number') {
    return Number.isInteger(value)
      ? { kind: 'integer', value }
      : { kind: 'decimal', value };
  }
  if (typeof value === 'string') {
    if (OPTIONAL_ABSENT.has(value)) {
      return { kind: 'absent' };
    }
    const date = /^(\d{4})-(\d{2})-(\d{2})$/.exec(value);
    if (date) {
      return {
        kind: 'date',
        value: {
          year: Number(date[1]),
          month: Number(date[2]),
          day: Number(date[3]),
        },
      };
    }
    const rational = /^(-?\d+)\/(\d+)$/.exec(value);
    if (rational) {
      return {
        kind: 'decimal',
        value: Number(rational[1]) / Number(rational[2]),
      };
    }
    if (/^-?\d+\.\d+$/.test(value)) {
      return { kind: 'money', value: parseFloat(value).toFixed(2) };
    }
    if (/^-?\d+$/.test(value)) {
      return { kind: 'integer', value: Number(value) };
    }
    return { kind: 'enum', ctor: value };
  }
  if (Array.isArray(value)) {
    const values: [TraceValue, string | undefined][] = [];
    for (const v of value) {
      const tv = traceValueFromJson(v);
      if (tv !== undefined) {
        values.push([tv, undefined]);
      }
    }
    return { kind: 'array', values };
  }
  if (value !== null && typeof value === 'object') {
    const o = value as Record<string, JsonValue>;
    const keys = Object.keys(o);
    if (keys.length === 1 && OPTIONAL_PRESENT.has(keys[0])) {
      const x = o[keys[0]];
      const inner = Array.isArray(x) && x.length > 0 ? x[0] : x;
      return traceValueFromJson(inner);
    }
    if (keys.length === 1 && /^\p{Lu}/u.test(keys[0])) {
      return {
        kind: 'enum',
        ctor: keys[0],
        value: traceValueFromJson(o[keys[0]]),
      };
    }

    if (
      typeof o.years === 'number' &&
      typeof o.months === 'number' &&
      typeof o.days === 'number'
    ) {
      return {
        kind: 'duration',
        value: { years: o.years, months: o.months, days: o.days },
      };
    }
    let fields: Record<string, TraceValue> = {};
    for (const k of keys) {
      const tv = traceValueFromJson(o[k]);
      if (tv !== undefined) {
        fields[k] = tv;
      }
    }
    return { kind: 'struct', fields };
  }
}

export function traceValueFromRuntime(v: RuntimeValue): TraceValue | undefined {
  const rv = v.value;
  switch (rv.kind) {
    case 'Money':
      return { kind: 'money', value: (rv.value / 100).toFixed(2) };
    case 'Bool':
      return { kind: 'bool', value: rv.value };
    case 'Integer':
      return { kind: 'integer', value: rv.value };
    case 'Decimal':
      return { kind: 'decimal', value: rv.value };
    case 'Date':
      return { kind: 'date', value: rv.value };
    case 'Duration':
      return { kind: 'duration', value: rv.value };
    case 'Enum': {
      const [ctor, payload] = rv.value[1];
      if (payload === null) {
        return OPTIONAL_ABSENT.has(ctor)
          ? { kind: 'absent' }
          : { kind: 'enum', ctor };
      }
      if (OPTIONAL_PRESENT.has(ctor)) {
        return traceValueFromRuntime(payload.value);
      }
      return {
        kind: 'enum',
        ctor,
        value: traceValueFromRuntime(payload.value),
      };
    }
    case 'Struct': {
      const [, m] = rv.value;
      let fields: Record<string, TraceValue> = {};
      for (const [k, v] of m) {
        const tv = traceValueFromRuntime(v);
        if (tv !== undefined) {
          fields[k] = tv;
        }
      }
      return { kind: 'struct', fields };
    }
    case 'Array': {
      const values: [TraceValue, string | undefined][] = [];
      for (const item of rv.value) {
        const tv = traceValueFromRuntime(item);
        if (tv !== undefined) {
          const label = item.attrs.find(
            (a) => a.kind === 'ArrayItemLabel'
          )?.value;
          values.push([tv, label]);
        }
      }
      return { kind: 'array', values };
    }
  }
}

export function traceValueToRuntime(
  tv: TraceValue
): RuntimeValueRaw | undefined {
  switch (tv.kind) {
    case 'money':
      return { kind: 'Money', value: parseFloat(tv.value) * 100 };
    case 'bool':
      return { kind: 'Bool', value: tv.value };
    case 'integer':
      return { kind: 'Integer', value: tv.value };
    case 'decimal':
      return { kind: 'Decimal', value: tv.value };
    case 'date':
      return { kind: 'Date', value: tv.value };
    case 'duration':
      return { kind: 'Duration', value: tv.value };
    case 'absent': {
      const decl = {
        enum_name: 'Optional',
        constructors: new Map([['Absent', null]]),
        ctor_attrs: new Map(),
      };
      return { kind: 'Enum', value: [decl, ['Absent', null]] };
    }
    case 'enum': {
      if (tv.value === undefined) {
        const decl = {
          enum_name: tv.ctor,
          constructors: new Map([[tv.ctor, null]]),
          ctor_attrs: new Map(),
        };
        return { kind: 'Enum', value: [decl, [tv.ctor, null]] };
      }
    }
  }
}

export function formatTraceValue(
  v: TraceValue,
  intl: IntlShape,
  lang = 'en',
  all = false,
  indent = ''
): string | undefined {
  const inner = indent + '  ';
  switch (v.kind) {
    case 'money':
      return v.value;
    case 'bool':
      return intl.formatMessage({
        id: v.value ? 'true' : 'false',
      });
    case 'integer':
    case 'decimal':
      return String(v.value);
    case 'date': {
      const d = new Date(v.value.year, v.value.month - 1, v.value.day);
      return intl.formatDate(d);
    }
    case 'duration': {
      switch (lang) {
        case 'fr':
          return `${v.value.days}j ${v.value.months}m ${v.value.years}a`;
        default:
          return `${v.value.years}y ${v.value.months}m ${v.value.days}d`;
      }
    }
    case 'absent':
      return 'Absent';
    case 'enum': {
      if (v.value === undefined) {
        return v.ctor;
      }
      const content = formatTraceValue(v.value, intl, lang, all, indent);
      return content === undefined ? undefined : `${v.ctor} ${content}`;
    }
    case 'struct':
      if (!all) return undefined;
      if (Object.keys(v.fields).length === 0) return '{}';
      return `{\n${Object.entries(v.fields)
        .map(
          ([k, f]) =>
            `${inner}${k}: ${formatTraceValue(f, intl, lang, all, inner) ?? ''}`
        )
        .join(',\n')}\n${indent}}`;
    case 'array':
      if (!all) return undefined;
      if (v.values.length === 0) return '[]';
      return `[\n${v.values
        .map(
          ([x, label]) =>
            `${inner}${label ? `${label}: ` : ''}${formatTraceValue(x, intl, lang, all, inner) ?? ''}`
        )
        .join(',\n')}\n${indent}]`;
  }
}

export function inlineTraceValue(
  v: TraceValue,
  intl: IntlShape,
  lang = 'en'
): string | undefined {
  if (v.kind === 'array' && v.values.length === 0) return '[]';
  return formatTraceValue(v, intl, lang);
}

export function traceValueEqual(a: TraceValue, b: TraceValue): boolean {
  if (a.kind !== b.kind) return false;
  switch (a.kind) {
    case 'absent':
      return true;
    case 'bool':
    case 'integer':
    case 'decimal':
    case 'money':
      return a.value === (b as typeof a).value;
    case 'date': {
      const d = (b as typeof a).value;
      return (
        a.value.year === d.year &&
        a.value.month === d.month &&
        a.value.day === d.day
      );
    }
    case 'duration': {
      const d = (b as typeof a).value;
      return (
        a.value.years === d.years &&
        a.value.months === d.months &&
        a.value.days === d.days
      );
    }
    case 'enum': {
      const e = b as typeof a;
      if (a.ctor !== e.ctor) return false;
      if (a.value === undefined || e.value === undefined) {
        return a.value === e.value;
      }
      return traceValueEqual(a.value, e.value);
    }
    case 'struct': {
      const s = b as typeof a;
      const keys = Object.keys(a.fields);
      return (
        keys.length === Object.keys(s.fields).length &&
        keys.every(
          (k) =>
            s.fields[k] !== undefined &&
            traceValueEqual(a.fields[k], s.fields[k])
        )
      );
    }
    case 'array': {
      const arr = b as typeof a;
      return (
        a.values.length === arr.values.length &&
        a.values.every(([x], i) => traceValueEqual(x, arr.values[i][0]))
      );
    }
  }
}

function traceElementFromJson(e: JsonValue): TraceElement | null {
  if (
    e === null ||
    typeof e !== 'object' ||
    Array.isArray(e) ||
    typeof (e as Record<string, JsonValue>).element !== 'object' ||
    (e as Record<string, JsonValue>).element === null
  ) {
    return null;
  }
  const o = e as Record<string, JsonValue>;
  const element = o.element as Record<string, JsonValue>;
  if (!('kind' in element)) {
    return null;
  }
  const trace = Array.isArray(o.trace)
    ? o.trace
        .map(traceElementFromJson)
        .filter((x): x is TraceElement => x !== null)
    : undefined;
  return {
    element: element as unknown as TraceKind,
    pos: o.pos as unknown as CodeLocation | undefined,
    value: o.value !== undefined ? traceValueFromJson(o.value) : undefined,
    trace,
  };
}

export function traceFromJson(trace: JsonValue): TraceElement[] | null {
  if (!Array.isArray(trace)) {
    return null;
  }
  const elements = trace.map(traceElementFromJson);
  const looksLikeTrace = elements.every((e) => e !== null);
  return !looksLikeTrace ? null : (elements as TraceElement[]);
}

function mergeSteps(l: TraceVariable[]): TraceVariable[] {
  let acc: TraceVariable[] = [];
  for (const tv of l) {
    if (tv.kind === 'step') {
      const variables = mergeSteps(tv.variables);
      if (variables.length === 1 && variables[0].kind === 'step') {
        acc.push({ ...variables[0], name: `${tv.name}.${variables[0].name}` });
      } else {
        const vs = variables.filter(
          (tv) =>
            tv.kind === 'step' ||
            (tv.value !== undefined &&
              !(tv.value.kind === 'enum' && tv.value.value !== undefined))
        );
        if (vs.length !== 0) acc.push({ ...tv, variables });
      }
    } else {
      acc.push(tv);
    }
  }
  return acc;
}

function traceVariablesAux(
  trace: TraceElement[],
  acc: TraceVariable[] = []
): TraceVariable[] {
  for (const te of trace) {
    const k = te.element;
    const varCond =
      (k.kind === 'scope_var' && k.input !== 'only_input') ||
      k.kind === 'local_var';
    if (
      (k.kind === 'scope_call' || varCond) &&
      te.trace !== undefined &&
      typeof k.name === 'string'
    ) {
      const variables = traceVariablesAux(te.trace);
      if (variables.length === 0 && te.value !== undefined) {
        acc.push({
          kind: 'value',
          name: k.name,
          value: te.value,
        });
      } else if (variables.length !== 0) {
        if (
          varCond &&
          typeof k.name === 'string' &&
          te.value !== undefined &&
          te.value.kind !== 'struct' &&
          te.value.kind !== 'array'
        ) {
          acc.push({ kind: 'value', name: k.name, value: te.value });
        }
        acc.push({
          kind: 'step',
          name: k.name,
          variables,
          value: te.value,
          source: te,
        });
      }
    } else {
      if (varCond && typeof k.name === 'string') {
        acc.push({ kind: 'value', name: k.name, value: te.value });
      }
      if (te.trace !== undefined) {
        traceVariablesAux(te.trace, acc);
      }
    }
  }
  return acc;
}

function indexDuplicateSteps(variables: TraceVariable[]): TraceVariable[] {
  const counts = new Map<string, number>();
  for (const v of variables) {
    if (v.kind === 'step') counts.set(v.name, (counts.get(v.name) ?? 0) + 1);
  }
  const seen = new Map<string, number>();
  return variables.map((v) => {
    if (v.kind !== 'step') return v;
    const step = { ...v, variables: indexDuplicateSteps(v.variables) };
    if ((counts.get(v.name) ?? 0) > 1) {
      const i = seen.get(v.name) ?? 0;
      seen.set(v.name, i + 1);
      return { ...step, index: i };
    }
    return step;
  });
}

function traceVariables(trace: TraceElement[]): TraceVariable[] {
  return indexDuplicateSteps(mergeSteps(traceVariablesAux(trace)));
}

export function flattenSingleRules(trace: TraceElement[]): TraceElement[] {
  return trace.map((te) => {
    const children =
      te.trace === undefined ? undefined : flattenSingleRules(te.trace);
    const rules = (children ?? []).filter(
      (c) => c.element.kind === 'exception'
    );
    return {
      ...te,
      trace:
        te.element.kind === 'scope_var' && rules.length === 1
          ? children?.flatMap((c) => (c === rules[0] ? (c.trace ?? []) : [c]))
          : children,
    };
  });
}

export function flattenHiddenKinds(
  trace: TraceElement[],
  shows: (kind: string) => boolean
): TraceElement[] {
  return trace.flatMap((element) => {
    const kind = element.element.kind;
    const children =
      element.trace === undefined
        ? undefined
        : flattenHiddenKinds(element.trace, shows);
    return shows(kind) ? [{ ...element, trace: children }] : (children ?? []);
  });
}

export function stepIndexMap(trace: TraceElement[]): Map<TraceElement, number> {
  const map = new Map<TraceElement, number>();
  const walk = (variables: TraceVariable[]): void => {
    for (const v of variables) {
      if (v.kind !== 'step') continue;
      if (v.index !== undefined && v.source !== undefined) {
        map.set(v.source, v.index);
      }
      walk(v.variables);
    }
  };
  walk(traceVariables(trace));
  return map;
}

export function fieldValue(e: Event): string {
  return (e.target as { value?: string } | null)?.value ?? '';
}

export function posText(pos?: CodeLocation): string {
  if (!pos) return '';
  return `${pos.file}:${pos.start.line}`;
}

type Point = { line: number; character: number };

function before(a: Point, b: Point): boolean {
  return a.line !== b.line ? a.line < b.line : a.character < b.character;
}

function asLocation(v: JsonValue | undefined): CodeLocation | undefined {
  return v !== null &&
    typeof v === 'object' &&
    !Array.isArray(v) &&
    typeof (v as { file?: unknown }).file === 'string'
    ? (v as unknown as CodeLocation)
    : undefined;
}

function assignment(
  kind: TraceKind
): { name: string; pos?: CodeLocation } | undefined {
  if (kind.kind !== 'exception') return undefined;
  const v = kind.var as { name?: unknown; pos?: JsonValue } | null | undefined;
  return v != null && typeof v.name === 'string'
    ? { name: v.name, pos: asLocation(v.pos) }
    : undefined;
}

function isInput(kind: TraceKind): boolean {
  return (
    kind.kind === 'scope_var' &&
    (kind.input === 'only_input' || kind.input === 'reentrant')
  );
}

export function attachAssignments(trace: TraceElement[]): TraceElement[] {
  return trace.map((te) => {
    const children =
      te.trace === undefined ? undefined : attachAssignments(te.trace);
    return {
      ...te,
      trace:
        te.element.kind === 'scope_call' && children !== undefined
          ? groupAssignments(children)
          : children,
    };
  });
}

function groupAssignments(children: TraceElement[]): TraceElement[] {
  const inputs = new Set(
    children
      .filter((c) => isInput(c.element))
      .map((c) => c.element.name as string)
  );
  const assigned = new Map<string, TraceElement[]>();
  const rest: TraceElement[] = [];
  let current: TraceElement[] | undefined;
  for (const child of children) {
    const name = assignment(child.element)?.name;
    if (name !== undefined) {
      current = inputs.has(name) ? (assigned.get(name) ?? []) : undefined;
      if (current !== undefined) assigned.set(name, current);
    } else if (child.element.kind === 'scope_var') {
      current = undefined;
    }
    (current ?? rest).push(child);
  }
  return rest.map((c) => {
    const group = isInput(c.element)
      ? assigned.get(c.element.name as string)
      : undefined;
    return group === undefined
      ? c
      : { ...c, trace: [...group, ...(c.trace ?? [])] };
  });
}

const CALLS_ELSEWHERE = new Set(['scope_call', 'function_call']);

function unfulfilled(el: TraceElement): boolean {
  return (
    el.element.kind === 'exception' &&
    el.value?.kind === 'bool' &&
    !el.value.value
  );
}

export function definitionLocations(te: TraceElement): CodeLocation[] {
  const collect = (el: TraceElement): CodeLocation[] =>
    unfulfilled(el) ? [] : located(el);
  const located = (el: TraceElement): CodeLocation[] => [
    ...(assignment(el.element)?.pos === undefined
      ? []
      : [assignment(el.element)?.pos as CodeLocation]),
    ...(el.pos === undefined ? [] : [el.pos]),
    ...bindingLocations(el.element),
    ...(asLocation(el.element.cons_pos) === undefined
      ? []
      : [asLocation(el.element.cons_pos) as CodeLocation]),
    ...(CALLS_ELSEWHERE.has(el.element.kind)
      ? []
      : (el.trace ?? []).flatMap(collect)),
  ];
  return (te.trace ?? []).flatMap(collect);
}

export function definitionSpan(te: TraceElement): CodeLocation | undefined {
  const locations = definitionLocations(te);
  const first = locations[0];
  if (first === undefined) return undefined;
  const sameFile = locations.filter((p) => p.file === first.file);
  return sameFile.reduce(
    (span, p) => ({
      file: span.file,
      start: before(p.start, span.start) ? p.start : span.start,
      end: before(span.end, p.end) ? p.end : span.end,
      law_headings: span.law_headings,
    }),
    first
  );
}

function samePoint(a: Point, b: Point): boolean {
  return a.line === b.line && a.character === b.character;
}

function sameLocation(a?: CodeLocation, b?: CodeLocation): boolean {
  return (
    a !== undefined &&
    b !== undefined &&
    a.file === b.file &&
    samePoint(a.start, b.start) &&
    samePoint(a.end, b.end)
  );
}

function bindingLocations(kind: TraceKind): CodeLocation[] {
  if (kind.kind === 'local_var') {
    const decl = asLocation(kind.decl_pos);
    return decl === undefined ? [] : [decl];
  }
  if (kind.kind !== 'local_tup' || !Array.isArray(kind.names)) {
    return [];
  }
  return (kind.names as { decl_pos?: JsonValue }[])
    .map((n) => asLocation(n?.decl_pos))
    .filter((p): p is CodeLocation => p !== undefined);
}

export function elementCodeSpan(te: TraceElement): CodeLocation | undefined {
  const input = isInput(te.element);
  // A state reports the variable's declaration as pos, and its own as decl_pos
  const isState =
    te.element.kind === 'scope_var' &&
    typeof te.element.name === 'string' &&
    te.element.name.includes('#');
  const ownIsDeclaration = isState || sameLocation(te.pos, te.element.decl_pos);
  const bindings = bindingLocations(te.element);
  const locations = [
    ...(te.pos !== undefined && !ownIsDeclaration && !input ? [te.pos] : []),
    ...bindings,
    ...(CALLS_ELSEWHERE.has(te.element.kind) ? [] : definitionLocations(te)),
  ];
  const first = locations[0];
  if (first === undefined) return input ? undefined : te.pos;
  return locations
    .filter((p) => p.file === first.file)
    .reduce(
      (span, p) => ({
        file: span.file,
        start: before(p.start, span.start) ? p.start : span.start,
        end: before(span.end, p.end) ? p.end : span.end,
        law_headings: span.law_headings,
      }),
      first
    );
}

export function isAbsolutePath(file: string): boolean {
  return file.startsWith('/') || /^[a-zA-Z]:[\\/]/.test(file);
}

export function resolvePath(cwd: string, file: string): string {
  if (!cwd || isAbsolutePath(file)) {
    return file;
  }
  return `${cwd.replace(/[\\/]+$/, '')}/${file}`;
}

const lastSegment = (name: string): string =>
  name.slice(name.lastIndexOf('.') + 1);

const traceName = (name: string): string => name.replace('@', '#');

function sameFile(cwd: string, a: string, b: string): boolean {
  return resolvePath(cwd, a) === resolvePath(cwd, b);
}

function samePlace(cwd: string, a: DependencyPos, b: CodeLocation): boolean {
  return (
    sameFile(cwd, a.file, b.file) &&
    samePoint(a.start, b.start) &&
    samePoint(a.end_, b.end)
  );
}

function withinSpan(
  cwd: string,
  span: CodeLocation,
  pos: DependencyPos
): boolean {
  const atMost = (a: Point, b: Point): boolean =>
    a.line !== b.line ? a.line < b.line : a.character <= b.character;
  return (
    sameFile(cwd, pos.file, span.file) &&
    atMost(span.start, pos.start) &&
    atMost(pos.end_, span.end)
  );
}

function dependenciesIn(graph: DependencyGraph, id: string): string[] {
  return graph.edges
    .filter((e) => String(e.to_) === id)
    .map((e) => graph.nodes.get(String(e.from_)))
    .filter((n): n is string => n !== undefined);
}

function scopeCallNode(
  graph: DependencyGraph,
  te: TraceElement,
  cwd: string
): string | undefined {
  const pos = te.pos;
  const edge =
    pos === undefined
      ? undefined
      : graph.edges.find((e) => samePlace(cwd, e.pos, pos));
  if (edge !== undefined) {
    return String(edge.from_);
  }
  const name = te.element.name;
  if (typeof name !== 'string') return undefined;
  const matches = [...graph.nodes.entries()].filter(
    ([, v]) => lastSegment(v) === name
  );
  return matches.length === 1 ? matches[0][0] : undefined;
}

function dependenciesOf(
  graphs: DependencyGraphs | null,
  te: TraceElement,
  cwd: string
): string[] {
  if (graphs === null) return [];
  if (te.element.kind === 'scope_call') {
    const graph = graphs.inter_scopes;
    if (graph === undefined) return [];
    const id = scopeCallNode(graph, te, cwd);
    return id === undefined ? [] : dependenciesIn(graph, id).map(lastSegment);
  }
  if (te.element.kind !== 'scope_var') return [];
  const span = te.codeSpan ?? elementCodeSpan(te);
  if (span === undefined || graphs.intra_scopes === undefined) return [];
  const used = new Set<string>();
  for (const graph of graphs.intra_scopes.values()) {
    for (const edge of graph.edges) {
      if (!withinSpan(cwd, span, edge.pos)) continue;
      const name = graph.nodes.get(String(edge.from_));
      if (name !== undefined) used.add(traceName(name));
    }
  }
  return [...used];
}

export type DependencyFrame = { nodes: TraceElement[]; before: number };

export type Dependency = { name: string; value?: TraceValue };

function computedBefore(
  frames: DependencyFrame[],
  name: string
): TraceValue | undefined {
  for (const { nodes, before } of frames) {
    for (let i = before - 1; i >= 0; i--) {
      const node = nodes[i];
      if (node.element.kind === 'scope_var' && node.element.name === name) {
        return node.value;
      }
    }
  }
  return undefined;
}

export function dependencyValues(
  graphs: DependencyGraphs | null,
  te: TraceElement,
  cwd: string,
  frames: DependencyFrame[]
): Dependency[] {
  return dependenciesOf(graphs, te, cwd).map((name) => ({
    name,
    value: computedBefore(frames, name),
  }));
}

export function withCodeSpans(trace: TraceElement[]): TraceElement[] {
  return trace.map((element) => ({
    ...element,
    codeSpan: elementCodeSpan(element),
    trace:
      element.trace === undefined ? undefined : withCodeSpans(element.trace),
  }));
}

export const PANEL_HEIGHT_VAR = '--trace-panel-height';

export function variableSegment(v: TraceVariable): string {
  return v.kind === 'step' && v.index !== undefined
    ? `${v.name}[${v.index}]`
    : v.name;
}

export function variablePath(prefix: string, v: TraceVariable): string {
  const segment = variableSegment(v);
  return prefix ? `${prefix}.${segment}` : segment;
}

/** The variable at [path]: besides its value, it carries its own segment of
 *  the path as [name], with no need to split the path back. */
export function findTraceVariable(
  path: string,
  variables: TraceVariable[],
  prefix = ''
): TraceVariable | undefined {
  for (const v of variables) {
    const childPath = variablePath(prefix, v);
    if (childPath === path) return v;
    if (v.kind === 'step') {
      const found = findTraceVariable(path, v.variables, childPath);
      if (found !== undefined) return found;
    }
  }
  return undefined;
}

function findScope(
  scope: string,
  variables: TraceVariable[]
): Extract<TraceVariable, { kind: 'step' }> | undefined {
  for (const v of variables) {
    if (v.kind === 'step') {
      if (v.name.split('.').includes(scope)) return v;
      const sc = findScope(scope, v.variables);
      if (sc !== undefined) return sc;
    }
  }
}

function skipTestingScope(
  trace: TraceElement[],
  testing_scope_name: string
): TraceElement[] {
  if (trace.length == 1) {
    const testing_scope = trace[0];
    if (
      testing_scope.element.kind == 'scope_call' &&
      testing_scope.element.name == testing_scope_name &&
      testing_scope.trace !== undefined
    ) {
      return testing_scope.trace;
    }
  }
  return trace;
}

export function traceVariablesForTest(
  trace: TraceElement[],
  testing_scope: string,
  scope: string
): [TraceVariable | null, Record<string, TraceValue>] {
  let variable: TraceVariable | null = null;
  let outputs: Record<string, TraceValue> = {};
  if (trace !== undefined) {
    const allVariables = traceVariables(skipTestingScope(trace, testing_scope));
    const testedScope = findScope(scope, allVariables);
    if (testedScope !== undefined) {
      variable = testedScope;
      if (testedScope.value?.kind === 'struct') {
        outputs = testedScope.value.fields;
      } else if (testedScope.value !== undefined) {
        outputs = { output: testedScope.value };
      }
    }
  }
  return [variable, outputs];
}

function readTraceTestVariables(x: JsonValue): Map<string, TraceValue | null> {
  const map = new Map<string, TraceValue | null>();
  if (x !== null && typeof x === 'object' && !Array.isArray(x)) {
    const o = x as Record<string, JsonValue>;
    for (const name of Object.keys(o)) {
      if (o[name] === 'None') {
        map.set(name, null);
      } else if (Array.isArray(o[name]) && o[name][0] === 'Some') {
        const tv = traceValueFromRuntime(readRuntimeValue(o[name][1]));
        if (tv !== undefined) {
          map.set(name, tv);
        }
      }
    }
  }
  return map;
}

export function readTraceTest(x: JsonValue): TraceTest {
  const o = x as Record<string, JsonValue>;
  return {
    testing_scope: o['testing_scope'] as string,
    tested_scope: readScopeDef(o['tested_scope']),
    test_inputs: readTestInputs(o['test_inputs']),
    test_outputs: readTestOutputs(o['test_outputs']),
    variables: readTraceTestVariables(o['variables']),
    description: o['description'] as string,
    title: o['title'] as string,
  };
}

// -- Trace kind description ---------------------------------------------------

export type Tone =
  | 'scope'
  // The result of a sub-scope, shown as the call it is.
  | 'input'
  | 'context'
  | 'output'
  | 'local'
  | 'branch'
  | 'error'
  | 'plain';

export type Described = {
  symbol: string;
  label: string;
  detail?: string;
  className?: string;
  tone: Tone;
  showsValue: boolean;
  showsCode: boolean;
};

function detail(x: JsonValue): string {
  return typeof x === 'string' ? x : '';
}

export type ScopeVarRole = 'input' | 'context' | 'internal' | 'output';

// The role of a scope variable in its scope. An input or context variable
// that is also an output keeps its input role.
export function scopeVarRole(kind: TraceKind): ScopeVarRole {
  if (kind.input === 'reentrant') return 'context';
  if (kind.input === 'only_input') return 'input';
  if (kind.output === true) return 'output';
  return 'internal';
}

// The scope call among the children of an output or internal scope variable,
// if any: the variable is then the result of that sub-scope. A plain variable
// only traces its own computation (exceptions, conditions…).
// TODO: still a guess. To be replaced by a field the Catala compiler would put
// on the trace's scope variables, telling a sub-scope apart (ideally with the
// name of the scope called, for the label).
export function subScopeCall(te: TraceElement): TraceElement | undefined {
  if (te.element.kind !== 'scope_var') return undefined;
  const role = scopeVarRole(te.element);
  if (role !== 'output' && role !== 'internal') return undefined;
  return te.trace?.find((c) => c.element.kind === 'scope_call');
}

// How a node is shown: as its kind is, except for the result of a sub-scope,
// shown as the call it is, under the name of the scope called.
export function describeNode(te: TraceElement, intl: IntlShape): Described {
  const described = describeKind(te.element, intl);
  const call = subScopeCall(te);
  if (call === undefined) return described;
  return {
    ...described,
    label: intl.formatMessage({ id: 'trace.kind.subScopeCall' }),
    tone: 'scope',
  };
}

export function describeKind(kind: TraceKind, intl: IntlShape): Described {
  const t = (id: string): string => intl.formatMessage({ id });
  switch (kind.kind) {
    case 'scope_call':
      return {
        symbol: '→',
        label: t('trace.kind.scope'),
        detail: detail(kind.name),
        tone: 'scope',
        showsValue: true,
        showsCode: false,
      };
    case 'scope_var': {
      const role = scopeVarRole(kind);
      const [label, tone, className]: [string, Tone, string] =
        role === 'context'
          ? [t('trace.kind.scopeContextVariable'), 'context', 'context']
          : role === 'input'
            ? ['', 'input', 'input']
            : role === 'output'
              ? ['', 'output', 'output']
              : [t('trace.kind.scopeVariable'), 'plain', 'internal'];
      return {
        symbol: '≔',
        label,
        detail: detail(kind.name),
        tone,
        className,
        showsValue: true,
        showsCode: true,
      };
    }
    case 'local_var':
      return {
        symbol: '≔',
        label: t('trace.kind.localVariable'),
        detail: detail(kind.name),
        tone: 'local',
        showsValue: true,
        showsCode: true,
      };
    case 'local_tup':
      return {
        symbol: '≔',
        label: t('trace.kind.localVariables'),
        detail: Array.isArray(kind.names)
          ? (kind.names as { name?: unknown }[])
              .map((n) => String(n?.name ?? n))
              .join(', ')
          : undefined,
        tone: 'local',
        showsValue: true,
        showsCode: true,
      };
    case 'function_call':
      return {
        symbol: '→',
        label: t('trace.kind.function'),
        detail: detail(kind.name),
        tone: 'scope',
        showsValue: true,
        showsCode: true,
      };
    case 'branch_condition':
      return {
        symbol: '⊡',
        label: t('trace.kind.condition'),
        tone: 'branch',
        showsValue: true,
        showsCode: true,
      };
    case 'if_branching':
      return {
        symbol: '⊸',
        label: t('trace.kind.branchTaken'),
        tone: 'branch',
        showsValue: false,
        showsCode: true,
      };
    case 'match_branching':
      return {
        symbol: '⊸',
        label: t('trace.kind.branchCase'),
        detail: detail(kind.constructor as unknown as JsonValue),
        tone: 'branch',
        showsValue: false,
        showsCode: true,
      };
    case 'assertion':
      return {
        symbol: '⊹',
        label: t('trace.kind.assertion'),
        tone: 'plain',
        showsValue: false,
        showsCode: true,
      };
    case 'exception':
      return {
        symbol: '⊕',
        label: t('trace.kind.definition'),
        detail: kind.label !== undefined ? detail(kind.label) : undefined,
        tone: 'plain',
        showsValue: false,
        showsCode: true,
      };
    case 'error':
      return {
        symbol: '⨉',
        label: t('trace.kind.error'),
        detail: [detail(kind.type), detail(kind.message)]
          .filter(Boolean)
          .join(': '),
        tone: 'error',
        showsValue: false,
        showsCode: true,
      };
    default:
      return {
        symbol: '•',
        label: kind.kind,
        tone: 'plain',
        showsValue: false,
        showsCode: true,
      };
  }
}

// -- Expected vs. computed values ---------------------------------------------

export type Match = 'match' | 'mismatch' | undefined;

export type Expected = {
  variables: Map<string, TraceValue | null>;
  output: Map<string, Match>;
};

/** [variables] keyed by their path below the tested scope, as [stepPath]
 *  builds them. The stored paths start with the tested scope's step, [root]
 *  (e.g. `a.A`: the subscope variable of the testing scope, then the tested
 *  scope): that step is cut off whole, since its name may hold dots. They keep
 *  this prefix in the test file, where the compiler follows them from the
 *  testing scope. Paths outside of [root] are dropped. */
export function variablesBelowRoot<V>(
  variables: Map<string, V>,
  root: TraceVariable | null
): Map<string, V> {
  if (root === null) return new Map();
  const rootPrefix = `${variablePath('', root)}.`;
  const out = new Map<string, V>();
  for (const [path, value] of variables) {
    if (path.startsWith(rootPrefix)) {
      out.set(path.slice(rootPrefix.length), value);
    }
  }
  return out;
}

export function nodeMatchState(
  expected: Expected,
  path: string,
  value: TraceValue
): Match {
  const varExp = expected.variables.get(path);
  if (varExp !== undefined && varExp !== null) {
    return traceValueEqual(varExp, value) ? 'match' : 'mismatch';
  }
  return expected.output.get(path);
}

export function subtreeHasMismatch(
  el: TraceElement,
  step: PathStep,
  expected: Expected,
  stepIndices: Map<TraceElement, number>
): boolean {
  if (
    step.testedScope === undefined &&
    (el.element.kind === 'scope_var' || el.element.kind === 'local_var') &&
    el.value !== undefined &&
    nodeMatchState(expected, step.prefix, el.value) === 'mismatch'
  ) {
    return true;
  }
  return (el.trace ?? []).some((c) =>
    subtreeHasMismatch(c, stepPath(c, step, stepIndices), expected, stepIndices)
  );
}

// -- Filtering ----------------------------------------------------------------

export function filterMatches(
  el: TraceElement,
  filters: Filter[],
  intl: IntlShape,
  kind: FilterKind
): [Filter[], boolean] {
  const { label, detail } = describeNode(el, intl);
  const value =
    el.value !== undefined ? formatTraceValue(el.value, intl) : undefined;
  const text = [
    label,
    detail ?? '',
    value ?? '',
    posText(el.pos),
    JSON.stringify(el.element),
  ]
    .join(' ')
    .toLowerCase();
  const anyIncluded =
    kind === 'or' &&
    filters.some((f) => f.option == 'include' && text.includes(f.filter));
  let remaining_filters = [];
  let exclusion = false;
  for (let filter of filters) {
    if (
      filter.option == 'include' &&
      (anyIncluded || text.includes(filter.filter))
    ) {
      continue;
    } else if (filter.option == 'ignore') {
      continue;
    } else if (text.includes(filter.filter) && filter.option == 'exclude') {
      exclusion = true;
    } else {
      remaining_filters.push(filter);
    }
  }
  return [remaining_filters, exclusion];
}

export function subtreeMatches(
  el: TraceElement,
  filters: Filter[],
  intl: IntlShape,
  kind: FilterKind
): boolean {
  let [remaining_filters, forbidden] = filterMatches(el, filters, intl, kind);
  if (forbidden) {
    return false;
  }
  if (remaining_filters.every((f) => f.option == 'exclude')) {
    return true;
  }
  const children = Array.isArray(el.trace) ? el.trace : [];
  return children.some((c) => subtreeMatches(c, remaining_filters, intl, kind));
}

function indexedSegment(
  el: TraceElement,
  name: string,
  stepIndices: Map<TraceElement, number>
): string {
  const index = stepIndices.get(el);
  return index !== undefined ? `${name}[${index}]` : name;
}

export type PathStep = { prefix: string; testedScope?: string };

export function stepPath(
  el: TraceElement,
  { prefix, testedScope }: PathStep,
  stepIndices: Map<TraceElement, number>
): PathStep {
  const { kind, name } = el.element;
  if (
    (kind === 'scope_call' || kind === 'scope_var' || kind === 'local_var') &&
    typeof name === 'string'
  ) {
    if (name === testedScope) {
      return { prefix, testedScope: undefined };
    }
    if (testedScope === undefined) {
      const segment = indexedSegment(el, name, stepIndices);
      return { prefix: prefix ? `${prefix}.${segment}` : segment, testedScope };
    }
  }
  return { prefix, testedScope };
}

function stepInto(
  te: TraceElement,
  prefix: string,
  testedScope: string | undefined,
  stepIndices: Map<TraceElement, number>
): {
  children: TraceElement[];
  prefix: string;
  testedScope: string | undefined;
} {
  const step = stepPath(te, { prefix, testedScope }, stepIndices);
  return {
    children: te.trace ?? [],
    prefix: step.prefix,
    testedScope: step.testedScope,
  };
}

export function closestFilterMatch(
  roots: TraceElement[],
  filters: Filter[],
  intl: IntlShape,
  kind: FilterKind,
  stepIndices: Map<TraceElement, number>,
  testedScope: string | undefined
): {
  roots: TraceElement[];
  prefix: string;
  testedScope: string | undefined;
} {
  let level = roots;
  let prefix = '';
  let scope = testedScope;
  let active = filters;
  let closest = { roots, prefix, testedScope: scope };
  for (;;) {
    const matching = level.filter((el) =>
      subtreeMatches(el, active, intl, kind)
    );
    if (matching.length !== 1) {
      return closest;
    }
    const [only] = matching;
    closest = { roots: [only], prefix, testedScope: scope };
    const [remaining, excluded] = filterMatches(only, active, intl, kind);
    if (excluded || remaining.every((pin) => pin.option === 'exclude')) {
      return closest;
    }
    const stepped = stepInto(only, prefix, scope, stepIndices);
    if (stepped.children.length === 0) {
      return closest;
    }
    level = stepped.children;
    active = remaining;
    prefix = stepped.prefix;
    scope = stepped.testedScope;
  }
}
