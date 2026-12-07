/**
 * Type name extraction utilities for displaying Catala types in the UI.
 */

import type { IntlShape } from 'react-intl';
import type { EnumDeclaration, Typ } from '../generated/catala_types';
import { assertUnreachable } from '../shared/util';

/**
 * Extract the simple name from a module-qualified name.
 * E.g., "Catala_runtime.Person" → "Person"
 *
 * Note: This assumes dots only appear as module separators, not within
 * identifiers. Catala identifiers are alphanumeric with underscores.
 */
export function extractSimpleName(qualifiedName: string): string {
  return qualifiedName.split('.').pop() ?? qualifiedName;
}

export function getTypeName(typ: Typ): string {
  switch (typ.kind) {
    case 'TStruct':
      return extractSimpleName(typ.value.struct_name);
    case 'TScopeCall':
      return extractSimpleName(typ.value.scope_name);
    case 'TEnum':
      return extractSimpleName(typ.value.enum_name);
    case 'TArray':
      return `${getTypeName(typ.value)}[]`;
    case 'TInt':
      return 'Integer';
    case 'TBool':
      return 'Boolean';
    case 'TRat':
      return 'Decimal';
    case 'TMoney':
      return 'Money';
    case 'TDate':
      return 'Date';
    case 'TDuration':
      return 'Duration';
    case 'TUnit':
      return 'Unit';
    case 'TTuple':
      return 'Tuple';
    case 'TOption':
      return `${getTypeName(typ.value)}?`;
    case 'TArrow':
      return 'Function';
    case 'TUnset':
      return 'Unset';
    default:
      return assertUnreachable(typ);
  }
}

export function getTypeDisplayName(typ: Typ, intl: IntlShape): string {
  switch (typ.kind) {
    case 'TBool':
      return intl.formatMessage({ id: 'type.boolean' });
    case 'TInt':
      return intl.formatMessage({ id: 'type.integer' });
    case 'TRat':
      return intl.formatMessage({ id: 'type.decimal' });
    case 'TMoney':
      return intl.formatMessage({ id: 'type.money' });
    case 'TDate':
      return intl.formatMessage({ id: 'type.date' });
    case 'TDuration':
      return intl.formatMessage({ id: 'type.duration' });
    case 'TArray': {
      const baseType = getTypeDisplayName(typ.value, intl);
      return intl.formatMessage({ id: 'type.array' }, { baseType });
    }
    case 'TOption': {
      const baseType = getTypeDisplayName(typ.value, intl);
      return intl.formatMessage({ id: 'type.optional' }, { baseType });
    }
    case 'TTuple':
      return intl.formatMessage({ id: 'type.tuple' });
    case 'TStruct':
      return extractSimpleName(typ.value.struct_name);
    case 'TScopeCall':
      return intl.formatMessage(
        { id: 'type.scopeCall' },
        { scope: extractSimpleName(typ.value.scope_name) }
      );
    case 'TEnum':
      return extractSimpleName(typ.value.enum_name);
    case 'TArrow':
      throw new Error('Unexpected type: TArrow');
    case 'TUnit':
      throw new Error('Unexpected type: TUnit');
    case 'TUnset':
      return intl.formatMessage({ id: 'type.unset' });
    default:
      return assertUnreachable(typ);
  }
}

export const OPTION_ENUM_NAME = 'Optional';

export function isOptionDeclaration(decl: EnumDeclaration): boolean {
  return decl.enum_name === OPTION_ENUM_NAME;
}

export function getOptionCtorLabel(name: string, intl: IntlShape): string {
  switch (name) {
    case 'Absent':
      return intl.formatMessage({ id: 'option.absent' });
    case 'Present':
      return intl.formatMessage({ id: 'option.present' });
    default:
      return name;
  }
}
