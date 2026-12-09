import type {
  Typ,
  StructDeclaration,
  EnumDeclaration,
  TestValue,
  TestValueRaw,
  ValueDef,
  TestIo,
  Option,
} from '../src/generated/catala_types';

export function tStruct(name: string, fields: Map<string, Typ>): Typ {
  return { kind: 'TStruct', value: { struct_name: name, fields } };
}

export function tEnum(name: string, ctors: Map<string, Option<Typ>>): Typ {
  return {
    kind: 'TEnum',
    value: { enum_name: name, constructors: ctors, ctor_attrs: new Map() },
  };
}

export function tRat(): Typ {
  return { kind: 'TRat' } as Typ;
}

function rv(raw: TestValueRaw): TestValue {
  return { value: raw, attrs: [] };
}

function vd(r: TestValue): ValueDef {
  return { value: r };
}

export function io(typ: Typ, r?: TestValue): TestIo {
  return { typ, value: r ? vd(r) : undefined };
}

export function structValue(
  decl: StructDeclaration,
  fields: Map<string, TestValue>
): TestValue {
  return rv({ kind: 'Struct', value: [decl, fields] });
}

export function enumValue(
  decl: EnumDeclaration,
  label: string,
  payload?: TestValue | null
): TestValue {
  return rv({
    kind: 'Enum',
    value: [decl, [label, payload ? { value: payload } : null]],
  });
}
