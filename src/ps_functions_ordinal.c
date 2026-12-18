/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include "ps_functions.h"
#include "ps_functions_internal.h"
#include "ps_system.h"
#include "ps_type_definition.h"

/******************************************************************************/
/* ORDINAL                                                                    */
/******************************************************************************/

ps_error ps_function_odd(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_ordinal(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_ORDINAL,
                                                     "Odd: Ordinal expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_boolean;
    switch (ps_value_get_base(value))
    {
    case PS_TYPE_UNSIGNED:
        result->data.b = (ps_boolean)((value->data.u & 1) != 0);
        break;
    case PS_TYPE_INTEGER:
        result->data.b = (ps_boolean)((value->data.i & 1) != 0);
        break;
    default:
        break;
    }
    return PS_ERROR_NONE;
}

ps_error ps_function_even(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_ordinal(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_ORDINAL,
                                                     "Even: Ordinal expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_boolean;
    switch (ps_value_get_base(value))
    {
    case PS_TYPE_UNSIGNED:
        result->data.b = (ps_boolean)((value->data.u & 1) == 0);
        break;
    case PS_TYPE_INTEGER:
        result->data.b = (ps_boolean)((value->data.i & 1) == 0);
        break;
    default:
        break;
    }
    return PS_ERROR_NONE;
}

ps_error ps_function_ord(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_ordinal(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_UNEXPECTED_TYPE,
                                                     "Ord: Ordinal expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    switch (ps_value_get_base(value))
    {
    case PS_TYPE_BOOLEAN:
        // ord(false) => 0 / ord(true) => 1
        result->data.u = value->data.b ? 1 : 0;
        break;
    case PS_TYPE_CHAR:
        // ord('0') => 48 / ord('A') => 65 / ...
        result->data.u = (ps_unsigned)(value->data.c);
        break;
    case PS_TYPE_UNSIGNED:
        // enum has unsigned as base type
        result->data.u = value->data.u;
        break;
    default:
        break;
    }
    result->type = &ps_system_unsigned;
    return PS_ERROR_NONE;
}

ps_error ps_function_chr(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_ordinal(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_ORDINAL,
                                                     "Chr: Ordinal expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_char;
    switch (ps_value_get_base(value))
    {
    case PS_TYPE_UNSIGNED:
        if (interpreter->range_check && value->data.u > PS_CHAR_MAX)
            return PS_ERROR_OUT_OF_RANGE;
        result->data.c = (ps_char)(value->data.u);
        break;
    case PS_TYPE_INTEGER:
        if (interpreter->range_check && (value->data.i < 0 || value->data.i > PS_CHAR_MAX))
            return PS_ERROR_OUT_OF_RANGE;
        result->data.c = (ps_char)(value->data.i);
        break;
    default:
        break;
    }
    return PS_ERROR_NONE;
}

static ps_error ps_function_low_or_high_subrange(ps_symbol *type, ps_value *result, bool low)
{
    const ps_type_definition *type_def = type->value->data.t;
    if (type_def->type != PS_TYPE_SUBRANGE)
        return PS_ERROR_UNEXPECTED_TYPE;
    switch (type_def->base)
    {
    case PS_TYPE_CHAR:
        result->type = &ps_system_char;
        result->data.c = low ? type_def->def.g.c.min : type_def->def.g.c.max;
        break;
    case PS_TYPE_INTEGER:
        result->type = &ps_system_integer;
        result->data.i = low ? type_def->def.g.i.min : type_def->def.g.i.max;
        break;
    case PS_TYPE_UNSIGNED:
        result->type = &ps_system_unsigned;
        result->data.u = low ? type_def->def.g.u.min : type_def->def.g.u.max;
        break;
    case PS_TYPE_ENUM:
        result->type = /*(ps_symbol *)*/ type;
        result->data.u = low ? type_def->def.g.e.min : type_def->def.g.e.max;
        break;
    default:
        return PS_ERROR_UNEXPECTED_TYPE;
    }
    return PS_ERROR_NONE;
}

static ps_error ps_function_low_or_high_type(ps_interpreter *interpreter, ps_symbol *type, ps_value *result, bool low)
{
    const ps_type_definition *type_def = type->value->data.t;
    ps_symbol *subrange = NULL;

    switch (type_def->type)
    {
    case PS_TYPE_CHAR:
        result->type = &ps_system_char;
        result->data.c = low ? (ps_char)'\0' : PS_CHAR_MAX;
        break;
    case PS_TYPE_INTEGER:
        result->type = &ps_system_integer;
        result->data.i = low ? PS_INTEGER_MIN : PS_INTEGER_MAX;
        break;
    case PS_TYPE_UNSIGNED:
        result->type = &ps_system_unsigned;
        result->data.u = low ? 0 : PS_UNSIGNED_MAX;
        break;
    case PS_TYPE_ENUM:
        result->type = type;
        result->data.u = low ? 0 : type_def->def.e.count - 1;
        break;
    case PS_TYPE_BOOLEAN:
        result->type = &ps_system_boolean;
        result->data.b =
                low ? ps_system_constant_boolean_true.value->data.b : ps_system_constant_boolean_false.value->data.b;
        break;
    case PS_TYPE_ARRAY:
        subrange = type_def->def.a.subranges[0];
        return ps_function_low_or_high_type(interpreter, subrange, result, low);
    case PS_TYPE_SUBRANGE:
        return ps_function_low_or_high_subrange(type, result, low);
    default:
        return ps_function_return_error_with_message(interpreter, PS_ERROR_UNEXPECTED_TYPE,
                                                     "%s: (2) Type or Variable expected, got %s", low ? "Low" : "High",
                                                     ps_type_definition_get_name(type->value->data.t));
    }
    return PS_ERROR_NONE;
}

static ps_error ps_function_low_or_high(ps_interpreter *interpreter, ps_symbol *type_or_var, ps_value *result, bool low)
{
    ps_symbol *type = NULL;
    if (type_or_var->kind == PS_SYMBOL_KIND_TYPE_DEFINITION)
        type = type_or_var;
    else if (type_or_var->kind == PS_SYMBOL_KIND_VARIABLE)
        type = type_or_var->value->type;
    else
        return ps_function_return_error_with_message(interpreter, PS_ERROR_UNEXPECTED_TYPE,
                                                     "%s: Type or Variable expected, got %s", low ? "Low" : "High",
                                                     ps_symbol_get_kind_name(type_or_var->kind));
    return ps_function_low_or_high_type(interpreter, type, result, low);
}

ps_error ps_function_low(ps_interpreter *interpreter, ps_symbol *type, ps_value *result)
{
    return ps_function_low_or_high(interpreter, type, result, true);
}

ps_error ps_function_high(ps_interpreter *interpreter, ps_symbol *type, ps_value *result)
{
    return ps_function_low_or_high(interpreter, type, result, false);
}

static ps_error ps_function_pred_ius(const ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    switch (ps_value_get_type(value))
    {
    case PS_TYPE_INTEGER:
        // pred(min) => error / pred(i) => i - 1
        if (interpreter->range_check && value->data.i == PS_INTEGER_MIN)
            return PS_ERROR_OUT_OF_RANGE;
        result->data.i = value->data.i - 1;
        break;
    case PS_TYPE_UNSIGNED:
        // pred(0) => error / pred(u) => u - 1
        if (interpreter->range_check && value->data.u == 0)
            return PS_ERROR_OUT_OF_RANGE;
        result->data.u = value->data.u - 1;
        break;
    case PS_TYPE_SUBRANGE:
        switch (ps_value_get_base(value))
        {
        case PS_TYPE_CHAR:
            if (interpreter->range_check && value->data.c <= value->type->value->data.t->def.g.c.min)
                return PS_ERROR_OUT_OF_RANGE;
            result->data.c = value->data.c - 1;
            break;
        case PS_TYPE_INTEGER:
            if (interpreter->range_check && value->data.i <= value->type->value->data.t->def.g.i.min)
                return PS_ERROR_OUT_OF_RANGE;
            result->data.i = value->data.i - 1;
            break;
        case PS_TYPE_UNSIGNED:
            if (interpreter->range_check && value->data.u <= value->type->value->data.t->def.g.u.min)
                return PS_ERROR_OUT_OF_RANGE;
            result->data.u = value->data.u - 1;
            break;
        case PS_TYPE_ENUM:
            if (interpreter->range_check && value->data.u <= value->type->value->data.t->def.g.e.min)
                return PS_ERROR_OUT_OF_RANGE;
            result->data.u = value->data.u - 1;
            break;
        default:
            break;
        }
        break;
    default:
        break;
    }
    result->type = value->type;
    return PS_ERROR_NONE;
}

static ps_error ps_function_pred_ceb(const ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    switch (ps_value_get_type(value))
    {
    case PS_TYPE_CHAR:
        // pred(NUL) => error / pred(c) => c - 1
        if (interpreter->range_check && value->data.c == 0)
            return PS_ERROR_OUT_OF_RANGE;
        result->data.c = (ps_char)(value->data.c - 1);
        break;
    case PS_TYPE_ENUM:
        // pred(0) => error / pred(u) => u - 1
        if (interpreter->range_check && value->data.u == 0)
            return PS_ERROR_OUT_OF_RANGE;
        result->data.u = value->data.u - 1;
        break;
    case PS_TYPE_BOOLEAN:
        // pred(true) => false / pred(false) => error
        if (interpreter->range_check && !value->data.b)
            return PS_ERROR_OUT_OF_RANGE;
        result->data.b = ps_system_constant_boolean_false.value->data.b;
        break;
    default:
        break;
    }
    result->type = value->type;
    return PS_ERROR_NONE;
}

ps_error ps_function_pred(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_valid(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_VALUE, "Pred: Invalid value");
    if (ps_value_is_integer(value) || ps_value_is_unsigned(value) || ps_value_is_subrange(value))
        return ps_function_pred_ius(interpreter, value, result);
    if (ps_value_is_ordinal(value))
        return ps_function_pred_ceb(interpreter, value, result);
    return ps_function_return_error_with_message(interpreter, PS_ERROR_UNEXPECTED_TYPE,
                                                 "Pred: Ordinal expected, got %s",
                                                 ps_type_definition_get_name(value->type->value->data.t));
}

static ps_error ps_function_succ_ius(const ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    switch (ps_value_get_type(value))
    {
    case PS_TYPE_INTEGER:
        // succ(max) => error / succ(i) => i + 1
        if (interpreter->range_check && value->data.i >= PS_INTEGER_MAX)
            return PS_ERROR_OUT_OF_RANGE;
        result->data.i = value->data.i + 1;
        break;
    case PS_TYPE_UNSIGNED:
        // succ(max) => error / succ(u) => u + 1
        if (interpreter->range_check && value->data.u >= PS_UNSIGNED_MAX)
            return PS_ERROR_OUT_OF_RANGE;
        result->data.u = value->data.u + 1;
        break;
    case PS_TYPE_SUBRANGE:
        switch (ps_value_get_base(value))
        {
        case PS_TYPE_CHAR:
            if (interpreter->range_check && value->data.c >= value->type->value->data.t->def.g.c.max)
                return PS_ERROR_OUT_OF_RANGE;
            result->data.c = value->data.c + 1;
            break;
        case PS_TYPE_INTEGER:
            if (interpreter->range_check && value->data.i >= value->type->value->data.t->def.g.i.max)
                return PS_ERROR_OUT_OF_RANGE;
            result->data.i = value->data.i + 1;
            break;
        case PS_TYPE_UNSIGNED:
            if (interpreter->range_check && value->data.u >= value->type->value->data.t->def.g.u.max)
                return PS_ERROR_OUT_OF_RANGE;
            result->data.u = value->data.u + 1;
            break;
        case PS_TYPE_ENUM:
            if (interpreter->range_check && value->data.u >= value->type->value->data.t->def.g.e.max)
                return PS_ERROR_OUT_OF_RANGE;
            result->data.u = value->data.u + 1;
            break;
        default:
            break;
        }
        break;
    default:
        break;
    }
    result->type = value->type;
    return PS_ERROR_NONE;
}

static ps_error ps_function_succ_ceb(const ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    result->type = value->type;
    switch (ps_value_get_type(value))
    {
    case PS_TYPE_CHAR:
        // succ(max) => error / succ(c) => c + 1
        if (interpreter->range_check && value->data.c == PS_CHAR_MAX)
            return PS_ERROR_OUT_OF_RANGE;
        result->data.c = (ps_char)(value->data.c + 1);
        break;
    case PS_TYPE_ENUM:
        // succ(max) => error / succ(u) => u + 1
        if (interpreter->range_check && value->data.u >= value->type->value->data.t->def.e.count - 1)
            return PS_ERROR_OUT_OF_RANGE;
        result->data.u = value->data.u + 1;
        break;
    case PS_TYPE_BOOLEAN:
        // succ(true) => error / succ(false) => true
        if (interpreter->range_check && value->data.b)
            return PS_ERROR_OUT_OF_RANGE;
        result->data.b = ps_system_constant_boolean_true.value->data.b;
        break;
    default:
        break;
    }
    result->type = value->type;
    return PS_ERROR_NONE;
}

ps_error ps_function_succ(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_valid(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_VALUE, "Succ: Invalid value");
    if (ps_value_is_integer(value) || ps_value_is_unsigned(value) || ps_value_is_subrange(value))
        return ps_function_succ_ius(interpreter, value, result);
    if (ps_value_is_ordinal(value))
        return ps_function_succ_ceb(interpreter, value, result);
    return ps_function_return_error_with_message(interpreter, PS_ERROR_UNEXPECTED_TYPE,
                                                 "Succ: Ordinal expected, got %s",
                                                 ps_type_definition_get_name(value->type->value->data.t));
}
