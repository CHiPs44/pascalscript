/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <assert.h>
#include <ctype.h>
#include <errno.h>
#include <stdio.h>
#include <string.h>

#include "ps_array.h"
#include "ps_error.h"
#include "ps_executable.h"
#include "ps_memory.h"
#include "ps_string.h"
#include "ps_string_heap.h"
#include "ps_symbol.h"
#include "ps_system.h"
#include "ps_type_definition.h"
#include "ps_value.h"

ps_value *ps_value_alloc(ps_symbol *type, ps_value_data data)
{
    ps_value *value = ps_memory_malloc(PS_MEMORY_VALUE, sizeof(ps_value));
    if (value == NULL)
        return NULL;
    value->type = type;
    value->data = data;
    value->allocated = true;
    value->string_heap_owned = false;
    return value;
}

ps_value *ps_value_free(ps_value *value)
{
    if (value == NULL || !value->allocated)
        return NULL;
    ps_value_type type = ps_value_get_type(value);
    switch (type)
    {
    case PS_TYPE_UNKNOWN:
        return NULL;
    case PS_TYPE_STRING:
        if (!value->string_heap_owned)
        {
            ps_string *string = value->data.s;
            ps_string_free(string);
        }
        break;
    case PS_TYPE_ARRAY:
        ps_array_free_data(value->data.a);
        break;
    case PS_TYPE_EXECUTABLE:
        ps_executable_free(value->data.x);
        break;
    case PS_TYPE_DEFINITION:
        ps_type_definition_free(value->data.t);
        break;
    default:
        break;
    }
    ps_memory_free(PS_MEMORY_VALUE, value);
    return NULL;
}

bool ps_value_is_valid(const ps_value *value)
{
    return value != NULL                  // not null
           && value->type != NULL         // has a type
           && value->type->value != NULL; // type has a value
                                          // && value->type->value->data.t != NULL;
}

bool ps_value_is_ordinal(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        const ps_type_definition *type_def = value->type->value->data.t;
        return ps_type_definition_is_ordinal(type_def);
    }
    return false;
}

bool ps_value_is_scalar(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        return ps_value_is_ordinal(value) || ps_value_is_real(value);
    }
    return false;
}

bool ps_value_is_number(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        ps_value_type type = value->type->value->data.t->type;
        ps_value_type base = value->type->value->data.t->base;
        return (type == PS_TYPE_UNSIGNED || type == PS_TYPE_INTEGER || type == PS_TYPE_REAL ||
                (type == PS_TYPE_SUBRANGE && base == PS_TYPE_UNSIGNED) ||
                (type == PS_TYPE_SUBRANGE && base == PS_TYPE_INTEGER));
    }
    return false;
}

bool ps_value_is_integer(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        ps_value_type type = value->type->value->data.t->type;
        ps_value_type base = value->type->value->data.t->base;
        return (type == PS_TYPE_INTEGER || (type == PS_TYPE_SUBRANGE && base == PS_TYPE_INTEGER));
    }
    return false;
}

bool ps_value_is_unsigned(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        ps_value_type type = value->type->value->data.t->type;
        ps_value_type base = value->type->value->data.t->base;
        return (type == PS_TYPE_UNSIGNED || (type == PS_TYPE_SUBRANGE && base == PS_TYPE_UNSIGNED));
    }
    return false;
}

bool ps_value_is_boolean(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        ps_value_type type = value->type->value->data.t->type;
        return type == PS_TYPE_BOOLEAN;
    }
    return false;
}

bool ps_value_is_real(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        ps_value_type type = value->type->value->data.t->type;
        ps_value_type base = value->type->value->data.t->base;
        if (type == PS_TYPE_REAL || base == PS_TYPE_REAL)
            return true;
    }
    return false;
}

bool ps_value_is_char(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        ps_value_type type = value->type->value->data.t->type;
        ps_value_type base = value->type->value->data.t->base;
        if (type == PS_TYPE_CHAR || (type == PS_TYPE_SUBRANGE && base == PS_TYPE_CHAR))
            return true;
    }
    return false;
}

bool ps_value_is_string(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        ps_value_type type = value->type->value->data.t->type;
        if (type == PS_TYPE_STRING)
            return true;
    }
    return false;
}

bool ps_value_is_array(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        ps_value_type type = value->type->value->data.t->type;
        if (type == PS_TYPE_ARRAY)
            return true;
    }
    return false;
}

bool ps_value_is_enum(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        ps_value_type type = value->type->value->data.t->type;
        if (type == PS_TYPE_ENUM)
            return true;
    }
    return false;
}

bool ps_value_is_subrange(const ps_value *value)
{
    if (ps_value_is_valid(value))
    {
        ps_value_type type = value->type->value->data.t->type;
        if (type == PS_TYPE_SUBRANGE)
            return true;
    }
    return false;
}

ps_value_type ps_value_get_type(const ps_value *value)
{
    if (!ps_value_is_valid(value))
        return PS_TYPE_UNKNOWN;
    return value->type->value->data.t->type;
}

ps_value_type ps_value_get_base(const ps_value *value)
{
    if (!ps_value_is_valid(value))
        return PS_TYPE_UNKNOWN;
    return value->type->value->data.t->base;
}

ps_error ps_value_copy_char(const ps_value *from, ps_value *to, bool range_check)
{
    if (range_check && ps_value_get_type(to) == PS_TYPE_SUBRANGE &&
        (from->data.c < to->type->value->data.t->def.g.c.min || from->data.c > to->type->value->data.t->def.g.c.max))
        return PS_ERROR_OUT_OF_RANGE;
    to->data.c = from->data.c;
    return PS_ERROR_NONE;
}

ps_error ps_value_copy_integer(const ps_value *from, ps_value *to, bool range_check)
{
    if (range_check && ps_value_get_type(to) == PS_TYPE_SUBRANGE &&
        (from->data.i < to->type->value->data.t->def.g.i.min || from->data.i > to->type->value->data.t->def.g.i.max))
        return PS_ERROR_OUT_OF_RANGE;
    to->data.i = from->data.i;
    return PS_ERROR_NONE;
}

ps_error ps_value_copy_unsigned(const ps_value *from, ps_value *to, bool range_check)
{
    if (range_check && ps_value_get_type(to) == PS_TYPE_SUBRANGE &&
        (from->data.u < to->type->value->data.t->def.g.u.min || from->data.u > to->type->value->data.t->def.g.u.max))
        return PS_ERROR_OUT_OF_RANGE;
    to->data.u = from->data.u;
    return PS_ERROR_NONE;
}

ps_error ps_value_copy_integer_to_unsigned(const ps_value *from, ps_value *to, bool range_check)
{
    if (range_check && from->data.i < 0)
        return PS_ERROR_OUT_OF_RANGE;
    if (range_check && ps_value_get_type(to) == PS_TYPE_SUBRANGE &&
        ((ps_unsigned)from->data.i < to->type->value->data.t->def.g.u.min ||
         (ps_unsigned)from->data.i > to->type->value->data.t->def.g.u.max))
        return PS_ERROR_OUT_OF_RANGE;
    to->data.u = (ps_unsigned)from->data.i;
    return PS_ERROR_NONE;
}

ps_error ps_value_copy_unsigned_to_integer(const ps_value *from, ps_value *to, bool range_check)
{
    if (range_check && from->data.u > PS_INTEGER_MAX)
        return PS_ERROR_OUT_OF_RANGE;
    if (range_check && ps_value_get_type(to) == PS_TYPE_SUBRANGE &&
        ((ps_integer)from->data.u < to->type->value->data.t->def.g.i.min ||
         (ps_integer)from->data.u > to->type->value->data.t->def.g.i.max))
        return PS_ERROR_OUT_OF_RANGE;
    to->data.i = (ps_integer)from->data.u;
    return PS_ERROR_NONE;
}

/** @brief Release the string currently owned by a value, according to its ownership flag */
static void ps_value_release_string(ps_string_heap *heap, ps_value *value)
{
    if (value->string_heap_owned)
        ps_string_heap_release(heap, value->data.s);
    else
        ps_string_free(value->data.s);
    value->data.s = NULL;
}

/** @brief Copy a string value into "to", routing it through the string heap (retain semantics) */
static ps_error ps_value_copy_string(ps_string_heap *heap, const ps_value *from, ps_value *to)
{
    assert(from->data.s != NULL);
    if (heap == NULL)
    {
        // Legacy mode without heap: share the pointer like before the heap existed,
        // the caller manages ownership (compiler, parser and array paths)
        to->data = from->data;
        return PS_ERROR_NONE;
    }
    ps_value_release_string(heap, to);
    to->data.s = ps_string_heap_retain(heap, from->data.s);
    if (to->data.s == NULL)
        return PS_ERROR_OUT_OF_MEMORY;
    to->string_heap_owned = true;
    return PS_ERROR_NONE;
}

ps_error ps_value_copy(const ps_value *from, ps_value *to, bool range_check, ps_string_heap *heap)
{
    ps_value_type from_base = ps_value_get_base(from);
    ps_value_type to_base = ps_value_get_base(to);
    // If destination type is not set, set it to source type
    if (to->type == &ps_system_none || to_base == PS_TYPE_UNKNOWN)
        to->type = from->type;
    // Same value type, just copy value
    if (from->type == to->type)
    {
        // String: retain (or add) the heap entry, never share the raw pointer
        if (from_base == PS_TYPE_STRING && to_base == PS_TYPE_STRING)
            return ps_value_copy_string(heap, from, to);
        if (from_base == PS_TYPE_ARRAY && to_base == PS_TYPE_ARRAY)
            return PS_ERROR_NOT_IMPLEMENTED;
        to->data = from->data;
        return PS_ERROR_NONE;
    }
    // Enum can only be copied to exact same enum type
    if (ps_value_get_type(from) == PS_TYPE_ENUM)
        return PS_ERROR_TYPE_MISMATCH;
    // Char => Char? (subrange)
    if (from_base == PS_TYPE_CHAR && to_base == PS_TYPE_CHAR)
        return ps_value_copy_char(from, to, range_check);
    // Integer => Integer? (subrange)
    if (from_base == PS_TYPE_INTEGER && to_base == PS_TYPE_INTEGER)
        return ps_value_copy_integer(from, to, range_check);
    // Unsigned => Unsigned? (subrange)
    if (from_base == PS_TYPE_UNSIGNED && to_base == PS_TYPE_UNSIGNED)
        return ps_value_copy_unsigned(from, to, range_check);
    // Integer => Unsigned?
    if (from_base == PS_TYPE_INTEGER && to_base == PS_TYPE_UNSIGNED)
        return ps_value_copy_integer_to_unsigned(from, to, range_check);
    // Unsigned => Integer?
    if (from_base == PS_TYPE_UNSIGNED && to_base == PS_TYPE_INTEGER)
        return ps_value_copy_unsigned_to_integer(from, to, range_check);
    // Integer => Real? (no range check needed, as real can hold all integer values)
    if (from_base == PS_TYPE_INTEGER && to_base == PS_TYPE_REAL)
    {
        to->data.r = (ps_real)from->data.i;
        return PS_ERROR_NONE;
    }
    // Unsigned => Real? (no range check needed, as real can hold all unsigned values)
    if (from_base == PS_TYPE_UNSIGNED && to_base == PS_TYPE_REAL)
    {
        to->data.r = (ps_real)from->data.u;
        return PS_ERROR_NONE;
    }
    if (from_base == PS_TYPE_CHAR && to_base == PS_TYPE_STRING)
    {
        if (heap != NULL)
        {
            ps_value_release_string(heap, to);
            ps_string *string = ps_string_create_char(from->data.c);
            if (string == NULL)
                return PS_ERROR_OUT_OF_MEMORY;
            to->data.s = ps_string_heap_retain(heap, string);
            ps_string_free(string); // retain never takes ownership of its argument
            if (to->data.s == NULL)
                return PS_ERROR_OUT_OF_MEMORY;
            to->string_heap_owned = true;
        }
        else
        {
            if (!to->string_heap_owned)
                to->data.s = ps_string_free(to->data.s);
            to->data.s = ps_string_create_char(from->data.c);
            if (to->data.s == NULL)
                return PS_ERROR_OUT_OF_MEMORY;
            to->string_heap_owned = false;
        }
        return PS_ERROR_NONE;
    }
    return PS_ERROR_TYPE_MISMATCH;
}

#define PS_VALUE_SET(__TYPE__, __X__)                                                                                  \
    if (value == NULL)                                                                                                 \
    {                                                                                                                  \
        value = ps_value_alloc(&__TYPE__, (ps_value_data){.__X__ = __X__});                                            \
        if (value == NULL)                                                                                             \
            return NULL;                                                                                               \
    }                                                                                                                  \
    else                                                                                                               \
    {                                                                                                                  \
        value->type = &__TYPE__;                                                                                       \
        value->data.__X__ = __X__;                                                                                     \
    }                                                                                                                  \
    return value

ps_value *ps_value_set_integer(ps_value *value, ps_integer i) { PS_VALUE_SET(ps_system_integer, i); }

ps_value *ps_value_set_unsigned(ps_value *value, ps_unsigned u) { PS_VALUE_SET(ps_system_unsigned, u); }

ps_value *ps_value_set_real(ps_value *value, ps_real r) { PS_VALUE_SET(ps_system_real, r); }

ps_value *ps_value_set_boolean(ps_value *value, ps_boolean b) { PS_VALUE_SET(ps_system_boolean, b); }

ps_value *ps_value_set_char(ps_value *value, ps_char c) { PS_VALUE_SET(ps_system_char, c); }

ps_value *ps_value_set_string(ps_value *value, ps_string *s) { PS_VALUE_SET(ps_system_string, s); }

#define NULL_VALUE                                                                                                     \
    {                                                                                                                  \
        if (debug)                                                                                                     \
        {                                                                                                              \
            snprintf(buffer, sizeof(buffer) - 1, "NULL VALUE");                                                        \
            return buffer;                                                                                             \
        }                                                                                                              \
        return NULL;                                                                                                   \
    }

#define NULL_TYPE                                                                                                      \
    {                                                                                                                  \
        if (debug)                                                                                                     \
        {                                                                                                              \
            snprintf(buffer, sizeof(buffer) - 1, "NULL __TYPE__ VALUE");                                               \
            return buffer;                                                                                             \
        }                                                                                                              \
        return NULL;                                                                                                   \
    }

#define ENUM_VALUE                                                                                                     \
    {                                                                                                                  \
        char *enum_value = ps_enum_get_string_value(value);                                                            \
        if (debug)                                                                                                     \
            snprintf(buffer, sizeof(buffer) - 1, "%s.%s (%u)", enum_value == NULL ? "NULL" : value->type->name,        \
                     enum_value == NULL ? "NULL" : enum_value, value->data.u);                                         \
        else                                                                                                           \
            snprintf(buffer, sizeof(buffer) - 1, "%s", enum_value == NULL ? "NULL" : enum_value);                      \
        return buffer;                                                                                                 \
    }

#define NONE_TYPE                                                                                                      \
    if (debug)                                                                                                         \
        snprintf(buffer, sizeof(buffer) - 1, "[none]");                                                                \
    else                                                                                                               \
        return NULL;

#define TYPE_DEF_VALUE                                                                                                 \
    if (debug)                                                                                                         \
        snprintf(buffer, sizeof(buffer) - 1, "%s@%p", value->type->name, (void *)(value->data.t));                     \
    else                                                                                                               \
        return NULL;

#define REAL_VALUE                                                                                                     \
    if (width > 0)                                                                                                     \
        if (precision == 0)                                                                                            \
            snprintf(buffer, sizeof(buffer) - 1, "%*" PS_REAL_FMT_WP, width, value->data.r);                           \
        else                                                                                                           \
            snprintf(buffer, sizeof(buffer) - 1, "%*.*" PS_REAL_FMT_WP, width, precision, value->data.r);              \
    else                                                                                                               \
        snprintf(buffer, sizeof(buffer) - 1, "%" PS_REAL_FMT, value->data.r);

#define INTEGER_VALUE                                                                                                  \
    if (debug)                                                                                                         \
        snprintf(buffer, sizeof(buffer) - 1, "%" PS_INTEGER_FMT_10 " / 0x%" PS_UNSIGNED_FMT_16, value->data.i,         \
                 value->data.i);                                                                                       \
    else if (width > 0)                                                                                                \
        snprintf(buffer, sizeof(buffer) - 1, "%*" PS_INTEGER_FMT_10, width, value->data.i);                            \
    else                                                                                                               \
        snprintf(buffer, sizeof(buffer) - 1, "%" PS_INTEGER_FMT_10, value->data.i);

#define UNSIGNED_VALUE                                                                                                 \
    if (debug)                                                                                                         \
        snprintf(buffer, sizeof(buffer) - 1, "%" PS_UNSIGNED_FMT_10 " / 0x%" PS_UNSIGNED_FMT_16, value->data.u,        \
                 value->data.u);                                                                                       \
    else if (width > 0)                                                                                                \
        snprintf(buffer, sizeof(buffer) - 1, "%*" PS_UNSIGNED_FMT_10, width, value->data.i);                           \
    else                                                                                                               \
        snprintf(buffer, sizeof(buffer) - 1, "%" PS_UNSIGNED_FMT_10, value->data.u);

#define CHAR_VALUE                                                                                                     \
    if (debug)                                                                                                         \
        snprintf(buffer, sizeof(buffer) - 1, "'%c' / %03d / 0x%02x", isprint(value->data.c) ? value->data.c : '.',     \
                 value->data.c, value->data.c);                                                                        \
    else                                                                                                               \
        snprintf(buffer, sizeof(buffer) - 1, "%c", value->data.c);

#define STRING_VALUE                                                                                                   \
    if (debug)                                                                                                         \
        if (value->data.s == NULL)                                                                                     \
            snprintf(buffer, sizeof(buffer) - 1, "NULL!");                                                             \
        else                                                                                                           \
            snprintf(buffer, sizeof(buffer) - 1, "%03d/%03d \"%.*s\"", value->data.s->len, value->data.s->max,         \
                     PS_IDENTIFIER_LEN - 10, value->data.s->str);                                                      \
    else                                                                                                               \
    {                                                                                                                  \
        memset(buffer, 0, sizeof(buffer));                                                                             \
        if (value->data.s != NULL)                                                                                     \
            memcpy(buffer, value->data.s->str, value->data.s->len);                                                    \
    }

#define EXECUTABLE_VALUE                                                                                               \
    executable = value->data.x;                                                                                        \
    if (executable == NULL)                                                                                            \
        snprintf(buffer, sizeof(buffer) - 1, "NULL!");                                                                 \
    else                                                                                                               \
        snprintf(buffer, sizeof(buffer) - 1, "%s@%p", ps_executable_get_kind_name(executable->kind),                   \
                 executable->address);

char *ps_value_to_string(const ps_value *value, bool debug, int16_t width, int16_t precision)
{
    static char buffer[256];
    const ps_executable *executable = NULL;

    if (value == NULL)
        NULL_VALUE
    if (value->type == NULL || value->type->value == NULL)
        NULL_TYPE
    if (value->type->value->data.t->type == PS_TYPE_ENUM)
    {
        const char *enum_value = ps_enum_get_string_value(value);
        if (debug)
            snprintf(buffer, sizeof(buffer) - 1, "%s.%s (%u)",
                     enum_value == NULL ? "NULL" : (const char *)value->type->name,
                     enum_value == NULL ? "NULL" : enum_value, value->data.u);
        else
            snprintf(buffer, sizeof(buffer) - 1, "%s", enum_value == NULL ? "NULL" : enum_value);
        return buffer;
    }
    switch (value->type->value->data.t->base)
    {
    case PS_TYPE_UNKNOWN:
        NONE_TYPE
        break;
    case PS_TYPE_DEFINITION:
        TYPE_DEF_VALUE
        break;
    case PS_TYPE_REAL:
        REAL_VALUE
        break;
    case PS_TYPE_INTEGER:
        INTEGER_VALUE
        break;
    case PS_TYPE_UNSIGNED:
        UNSIGNED_VALUE
        break;
    case PS_TYPE_BOOLEAN:
        snprintf(buffer, sizeof(buffer), "%s", value->data.b ? "TRUE" : "FALSE");
        break;
    case PS_TYPE_CHAR:
        CHAR_VALUE
        break;
    case PS_TYPE_STRING:
        // STRING_VALUE
        if (debug)
        {
            if (value->data.h > 1000)
                snprintf(buffer, sizeof(buffer), "***String(%d) / %p***",
                         value->data.s != NULL ? value->data.s->max : 0,
                         value->data.s != NULL ? value->data.s->str : NULL);
            else
                snprintf(buffer, sizeof(buffer), "***String: handle=%d***", value->data.h);
        }
        else
        {
            const char *string_value1 = value->data.s != NULL ? (const char *)value->data.s->str : NULL;
            const char *string_value2 = string_value1 != NULL ? string_value1 : "?NULL?";
            snprintf(buffer, sizeof(buffer), "%s", (value->data.h < 1000) ? "?VAR?" : string_value2);
        }
        break;
    case PS_TYPE_EXECUTABLE:
        EXECUTABLE_VALUE
        break;
    case PS_TYPE_ARRAY:
        snprintf(buffer, sizeof(buffer) - 1, "ARRAY[%d] OF %s", value->type->value->data.t->def.a.dimensions,
                 value->type->value->data.t->def.a.item_type->name);
        break;
    case PS_TYPE_POINTER:
        snprintf(buffer, sizeof(buffer) - 1, "%p", value->data.p);
        break;
    default:
        if (debug)
            snprintf(buffer, sizeof(buffer) - 1, "[? %s ?]", value->type->name);
        else
            return NULL;
        break;
    }
    return buffer;
}

char *ps_value_get_display_string(const ps_value *value, int16_t width, int16_t precision)
{
    return ps_value_to_string(value, false, width, precision);
}

char *ps_value_get_debug_string(const ps_value *value) { return ps_value_to_string(value, true, 0, 0); }

char *ps_value_get_type_name(const ps_value *value)
{
    char *type = "NULL!";
    if (value != NULL)
    {
        if (value->type == NULL)
            type = "TYPE!";
        else
            type = (char *)value->type->name;
    }
    return type;
}

char *ps_value_get_base_name(const ps_value *value)
{
    char *base = "NULL!";
    if (value != NULL)
    {
        if (value->type == NULL)
            base = "TYPE!";
        else if (value->type->value == NULL)
            base = "BASE!";
        else
            base = ps_value_type_get_name(value->type->value->data.t->base);
    }
    return base;
}

char *ps_value_dump(const ps_value *value)
{
    static char buffer[512];
    char *type = ps_value_get_type_name(value);
    char *base = ps_value_get_base_name(value);
    char *data = value == NULL ? "NULL!" : ps_value_get_debug_string(value);
    snprintf(buffer, sizeof(buffer) - 1, "VALUE: type=%s (base=%s), value=%s", type, base, data);
    return buffer;
}

void ps_value_debug(FILE *output, const char *message, const ps_value *value)
{
    if (output == NULL)
        output = stderr;
    fprintf(output, "DEBUG\t%s%s\n", message == NULL ? "" : message, ps_value_dump(value));
}

/* EOF */
