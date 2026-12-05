/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2025 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <assert.h>
#include <errno.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#include "ps_ast.h"
#include "ps_char.h"
#include "ps_error.h"
#include "ps_executable.h"
#include "ps_functions.h"
#include "ps_interpreter.h"
#include "ps_string.h"
#include "ps_string_heap.h"
#include "ps_symbol_table.h"
#include "ps_system.h"
#include "ps_token.h"
#include "ps_type_definition.h"
#include "ps_value.h"

/******************************************************************************/
/* STANDARD FUNCTIONS                                                         */
/******************************************************************************/

/* clang-format off */

PS_SYSTEM_FUNCTION(abs           , "ABS"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_abs           , NULL                )
PS_SYSTEM_FUNCTION(arctan        , "ARCTAN"      , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_arctan        , &ps_system_real     )
PS_SYSTEM_FUNCTION(chr           , "CHR"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_chr           , &ps_system_char     )
PS_SYSTEM_FUNCTION(cos           , "COS"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_cos           , &ps_system_real     )
PS_SYSTEM_FUNCTION(even          , "EVEN"        , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_even          , NULL                )
PS_SYSTEM_FUNCTION(exp           , "EXP"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_exp           , &ps_system_real     )
PS_SYSTEM_FUNCTION(frac          , "FRAC"        , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_frac          , &ps_system_real     )
PS_SYSTEM_FUNCTION(get_tick_count, "GETTICKCOUNT", PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_get_tick_count, &ps_system_unsigned )
PS_SYSTEM_FUNCTION(high          , "HIGH"        , PS_EXECUTABLE_FUNC_1ARG_S, .func_1arg_s, &ps_function_high          , NULL                )
PS_SYSTEM_FUNCTION(int           , "INT"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_int           , &ps_system_real     )
PS_SYSTEM_FUNCTION(length        , "LENGTH"      , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_length        , &ps_system_unsigned )
PS_SYSTEM_FUNCTION(ln            , "LN"          , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_ln            , &ps_system_real     )
PS_SYSTEM_FUNCTION(log10         , "LOG10"       , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_log10         , &ps_system_real     )
PS_SYSTEM_FUNCTION(log2          , "LOG2"        , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_log2          , &ps_system_real     )
PS_SYSTEM_FUNCTION(logn          , "LOGN"        , PS_EXECUTABLE_FUNC_2ARG_V, .func_2arg_v, &ps_function_logn          , &ps_system_real     )
PS_SYSTEM_FUNCTION(low           , "LOW"         , PS_EXECUTABLE_FUNC_1ARG_S, .func_1arg_s, &ps_function_low           , NULL                )
PS_SYSTEM_FUNCTION(lowercase     , "LOWERCASE"   , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_lowercase     , &ps_system_string   )
PS_SYSTEM_FUNCTION(odd           , "ODD"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_odd           , NULL                )
PS_SYSTEM_FUNCTION(ord           , "ORD"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_ord           , &ps_system_unsigned )
PS_SYSTEM_FUNCTION(pos           , "POS"         , PS_EXECUTABLE_FUNC_2ARG_V, .func_2arg_v, &ps_function_pos           , &ps_system_unsigned )
PS_SYSTEM_FUNCTION(power         , "POWER"       , PS_EXECUTABLE_FUNC_2ARG_V, .func_2arg_v, &ps_function_power         , &ps_system_real     )
PS_SYSTEM_FUNCTION(pred          , "PRED"        , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_pred          , NULL                )
PS_SYSTEM_FUNCTION(random        , "RANDOM"      , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_random        , NULL                )
PS_SYSTEM_FUNCTION(round         , "ROUND"       , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_round         , &ps_system_integer  )
PS_SYSTEM_FUNCTION(sin           , "SIN"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_sin           , &ps_system_real     )
PS_SYSTEM_FUNCTION(sqr           , "SQR"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_sqr           , &ps_system_real     )
PS_SYSTEM_FUNCTION(sqrt          , "SQRT"        , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_sqrt          , &ps_system_real     )
PS_SYSTEM_FUNCTION(succ          , "SUCC"        , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_succ          , NULL                )
PS_SYSTEM_FUNCTION(tan           , "TAN"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_tan           , &ps_system_real     )
PS_SYSTEM_FUNCTION(trunc         , "TRUNC"       , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_trunc         , &ps_system_real     )
PS_SYSTEM_FUNCTION(uppercase     , "UPPERCASE"   , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_uppercase     , &ps_system_string   )

/* clang-format on */

bool ps_functions_init(ps_ast_block *system)
{
    ps_error system_error = PS_ERROR_NONE;
    // Math
    ADD_SYSTEM_SYMBOL(ps_system_function_abs)
    ADD_SYSTEM_SYMBOL(ps_system_function_arctan)
    ADD_SYSTEM_SYMBOL(ps_system_function_cos)
    ADD_SYSTEM_SYMBOL(ps_system_function_even)
    ADD_SYSTEM_SYMBOL(ps_system_function_exp)
    ADD_SYSTEM_SYMBOL(ps_system_function_frac)
    ADD_SYSTEM_SYMBOL(ps_system_function_int)
    ADD_SYSTEM_SYMBOL(ps_system_function_ln)
    ADD_SYSTEM_SYMBOL(ps_system_function_log10)
    ADD_SYSTEM_SYMBOL(ps_system_function_log2)
    ADD_SYSTEM_SYMBOL(ps_system_function_logn)
    ADD_SYSTEM_SYMBOL(ps_system_function_odd)
    ADD_SYSTEM_SYMBOL(ps_system_function_power)
    ADD_SYSTEM_SYMBOL(ps_system_function_random)
    ADD_SYSTEM_SYMBOL(ps_system_function_round)
    ADD_SYSTEM_SYMBOL(ps_system_function_sin)
    ADD_SYSTEM_SYMBOL(ps_system_function_sqr)
    ADD_SYSTEM_SYMBOL(ps_system_function_sqrt)
    ADD_SYSTEM_SYMBOL(ps_system_function_tan)
    ADD_SYSTEM_SYMBOL(ps_system_function_trunc)
    // Ordinal
    ADD_SYSTEM_SYMBOL(ps_system_function_chr)
    ADD_SYSTEM_SYMBOL(ps_system_function_high)
    ADD_SYSTEM_SYMBOL(ps_system_function_low)
    ADD_SYSTEM_SYMBOL(ps_system_function_ord)
    ADD_SYSTEM_SYMBOL(ps_system_function_pred)
    ADD_SYSTEM_SYMBOL(ps_system_function_succ)
    // String
    ADD_SYSTEM_SYMBOL(ps_system_function_length)
    ADD_SYSTEM_SYMBOL(ps_system_function_pos)
    ADD_SYSTEM_SYMBOL(ps_system_function_lowercase)
    ADD_SYSTEM_SYMBOL(ps_system_function_uppercase)
    // System
    ADD_SYSTEM_SYMBOL(ps_system_function_get_tick_count)
    return true;
error:
    return false;
}

ps_error ps_function_exec_1arg(ps_interpreter *interpreter, const ps_symbol *symbol, const ps_value *value,
                               ps_value *result)
{
    assert(interpreter != NULL);
    assert(symbol != NULL);
    assert(symbol->value != NULL);
    assert(symbol->value->data.x != NULL);
    ps_function_1arg_v function = symbol->value->data.x->func_1arg_v;
    if (function != &ps_function_random && function != &ps_function_get_tick_count)
        assert(value != NULL);
    assert(result != NULL);
    if (function == NULL)
    {
        ps_interpreter_set_message(interpreter, "Function '%s' not implemented", symbol->name);
        return PS_ERROR_NOT_IMPLEMENTED;
    }
    return function(interpreter, value, result);
}

ps_error ps_function_exec_1arg_s(ps_interpreter *interpreter, const ps_symbol *symbol, ps_symbol *type,
                                 ps_value *result)
{
    assert(interpreter != NULL);
    assert(symbol != NULL);
    assert(symbol->value != NULL);
    assert(result != NULL);
    ps_function_1arg_s function = (ps_function_1arg_s)(symbol->value->data.x->func_1arg_s);
    if (function == NULL)
    {
        ps_interpreter_set_message(interpreter, "Function '%s' not implemented", symbol->name);
        return PS_ERROR_NOT_IMPLEMENTED;
    }
    return function(interpreter, type, result);
}

ps_error ps_function_exec_2args(ps_interpreter *interpreter, const ps_symbol *symbol, const ps_value *a,
                                const ps_value *b, ps_value *result)
{
    assert(interpreter != NULL);
    assert(symbol != NULL);
    assert(symbol->value != NULL);
    assert(a != NULL);
    assert(b != NULL);
    assert(result != NULL);
    ps_function_2arg_v function = (ps_function_2arg_v)(symbol->value->data.x->func_2arg_v);
    if (function == NULL)
    {
        ps_interpreter_set_message(interpreter, "Function '%s' not implemented", symbol->name);
        return PS_ERROR_NOT_IMPLEMENTED;
    }
    return function(interpreter, a, b, result);
}

ps_error ps_function_return_error_with_message(ps_interpreter *interpreter, ps_error error, // NOSONAR
                                               const char *format, ...)
{
    va_list args;
    va_start(args, format);
    vsnprintf(interpreter->message, sizeof(interpreter->message), format, args); // NOSONAR
    va_end(args);
    return error;
}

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
        if (interpreter->range_check && value->data.u > (value->type->value->data.t->def.e.count))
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

/******************************************************************************/
/* MATH                                                                       */
/******************************************************************************/

ps_error ps_function_abs(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_number(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_UNEXPECTED_TYPE,
                                                     "Abs: Number expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    switch (value->type->value->data.t->base)
    {
    case PS_TYPE_UNSIGNED:
        // |u| => u
        result->data.u = value->data.u;
        break;
    case PS_TYPE_INTEGER:
        // |i| => abs(i)
        result->data.i = (ps_integer)abs(value->data.i); // NOSONAR
        break;
    case PS_TYPE_REAL:
        // |r| => fabs(r)
        result->data.r = (ps_real)fabs(value->data.r);
        break;
    default:
        break;
    }
    result->type = value->type;
    return PS_ERROR_NONE;
}

ps_error ps_function_trunc(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_UNEXPECTED_TYPE,
                                                     "Trunc: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double r = trunc(value->data.r);
    if (interpreter->range_check && (r < (ps_real)PS_INTEGER_MIN || r > (ps_real)PS_INTEGER_MAX))
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_integer;
    result->data.i = (ps_integer)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_round(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL,
                                                     "Round: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double r = round(value->data.r);
    if (interpreter->range_check && (r < PS_INTEGER_MIN || r > PS_INTEGER_MAX))
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_integer;
    result->data.i = (ps_integer)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_int(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Int: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_real;
    double r;
    modf(value->data.r, &r);
    result->data.r = (ps_real)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_frac(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Frac: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double i;
    result->data.r = (ps_real)modf(value->data.r, &i);
    result->type = &ps_system_real;
    return PS_ERROR_NONE;
}

ps_error ps_function_sin(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Sin: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_real;
    result->data.r = (ps_real)sin(value->data.r);
    return PS_ERROR_NONE;
}

ps_error ps_function_cos(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Cos: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_real;
    result->data.r = (ps_real)cos(value->data.r);
    return PS_ERROR_NONE;
}

ps_error ps_function_tan(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Tan: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double c = cos(value->data.r);
    if (c == 0.0)
        return PS_ERROR_DIVISION_BY_ZERO;
    double s = sin(value->data.r);
    double r = s / c;
    if (interpreter->range_check && (r < PS_REAL_MIN || r > PS_REAL_MAX))
        return PS_ERROR_OUT_OF_RANGE;
    result->data.r = (ps_real)r;
    result->type = &ps_system_real;
    return PS_ERROR_NONE;
}

ps_error ps_function_arctan(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL,
                                                     "ArcTan: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double r = atan(value->data.r);
    if (errno != 0 || isnan(r) || isinf(r))
        return PS_ERROR_MATH_NAN_INF;
    if (interpreter->range_check && (r < PS_REAL_MIN || r > PS_REAL_MAX))
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_sqr(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Sqr: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    double r = value->data.r * value->data.r;
    if (interpreter->range_check && r > PS_REAL_MAX)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_sqrt(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Sqrt: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    if (value->data.r < 0.0)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)sqrt(value->data.r);
    return PS_ERROR_NONE;
}

ps_error ps_function_exp(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Exp: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_real;
    double r = exp(value->data.r);
    if (interpreter->range_check && r > PS_REAL_MAX)
        return PS_ERROR_OUT_OF_RANGE;
    result->data.r = (ps_real)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_ln(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Ln: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    if (value->data.r <= 0.0)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)log(value->data.r);
    return PS_ERROR_NONE;
}

ps_error ps_function_power(ps_interpreter *interpreter, const ps_value *a, const ps_value *b, ps_value *result)
{
    if (!ps_value_is_real(a) || !ps_value_is_real(b))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL,
                                                     "Power: Reals expected, got %s and %s",
                                                     ps_type_definition_get_name(a->type->value->data.t),
                                                     ps_type_definition_get_name(b->type->value->data.t));
    result->type = &ps_system_real;
    double r = pow(a->data.r, b->data.r);
    if (interpreter->range_check && (r < PS_REAL_MIN || r > PS_REAL_MAX))
        return PS_ERROR_OUT_OF_RANGE;
    result->data.r = (ps_real)r;
    return PS_ERROR_NONE;
}

ps_error ps_function_log10(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL,
                                                     "Log10: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    if (value->data.r <= 0.0)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)log10(value->data.r);
    return PS_ERROR_NONE;
}

ps_error ps_function_log2(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL, "Log2: Real expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    if (value->data.r <= 0.0)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)(log(value->data.r) / log(2.0));
    return PS_ERROR_NONE;
}

ps_error ps_function_logn(ps_interpreter *interpreter, const ps_value *base, const ps_value *value, ps_value *result)
{
    if (!ps_value_is_real(base) || !ps_value_is_real(value))
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_REAL,
                                                     "LogN: Reals expected, got %s and %s",
                                                     ps_type_definition_get_name(base->type->value->data.t),
                                                     ps_type_definition_get_name(value->type->value->data.t));
    if (base->data.r <= 0.0 || base->data.r == 1.0 || value->data.r <= 0.0)
        return PS_ERROR_OUT_OF_RANGE;
    result->type = &ps_system_real;
    result->data.r = (ps_real)(log(value->data.r) / log(base->data.r));
    return PS_ERROR_NONE;
}

/******************************************************************************/
/* STRINGS                                                                    */
/******************************************************************************/

ps_error ps_function_length(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    ps_string_len len = 0;
    if (ps_value_is_char(value))
    {
        len = 1;
    }
    else if (ps_value_is_string(value))
    {
        len = value->data.s->len;
    }
    else
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                     "Length: String or Char expected, got %s",
                                                     ps_type_definition_get_name(value->type->value->data.t));
    result->type = &ps_system_unsigned;
    result->data.u = len;
    return PS_ERROR_NONE;
}

ps_error ps_function_lowercase(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (ps_value_is_char(value))
    {
        result->type = &ps_system_char;
        result->data.c = ps_char_lowercase(value->data.c);
        return PS_ERROR_NONE;
    }
    else if (ps_value_is_string(value))
    {
        ps_string *s = ps_string_lowercase(value->data.s);
        if (s == NULL)
            return PS_ERROR_OUT_OF_MEMORY;
        result->data.s = ps_string_heap_add(interpreter->string_heap, s);
        if (result->data.s == NULL)
        {
            s = ps_string_free(s);
            return PS_ERROR_OUT_OF_MEMORY;
        }
        result->type = &ps_system_string;
        return PS_ERROR_NONE;
    }
    return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                 "LowerCase: String or Char expected, got %s",
                                                 ps_type_definition_get_name(value->type->value->data.t));
}

ps_error ps_function_uppercase(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (ps_value_is_char(value))
    {
        result->type = &ps_system_char;
        result->data.c = ps_char_uppercase(value->data.c);
        return PS_ERROR_NONE;
    }
    else if (ps_value_is_string(value))
    {
        ps_string *s = ps_string_uppercase(value->data.s);
        if (s == NULL)
            return PS_ERROR_OUT_OF_MEMORY;
        result->data.s = ps_string_heap_add(interpreter->string_heap, s);
        if (result->data.s == NULL)
        {
            s = ps_string_free(s);
            return PS_ERROR_OUT_OF_MEMORY;
        }
        result->type = &ps_system_string;
        return PS_ERROR_NONE;
    }
    return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                 "UpperCase: String or Char expected, got %s",
                                                 ps_type_definition_get_name(value->type->value->data.t));
}

ps_error ps_function_pos(ps_interpreter *interpreter, const ps_value *needle, const ps_value *haystack,
                         ps_value *result)
{
    bool needle_is_char = ps_value_is_char(needle);
    bool needle_is_string = ps_value_is_string(needle);
    if (!needle_is_char && !needle_is_string)
    {
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_CHAR_OR_STRING,
                                                     "Pos: Char or String expected, got %s",
                                                     ps_type_definition_get_name(needle->type->value->data.t));
    }
    if (!ps_value_is_string(haystack))
    {
        return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_STRING,
                                                     "Pos: String expected, got %s",
                                                     ps_type_definition_get_name(haystack->type->value->data.t));
    }
    ps_string *string_needle = ps_value_is_char(needle) ? ps_string_create_char(needle->data.c) : needle->data.s;
    ps_string_len position = ps_string_position(string_needle, haystack->data.s);
    result->type = &ps_system_unsigned;
    result->data.u = (ps_unsigned)position;
    if (ps_value_is_char(needle))
        (void)ps_string_free(string_needle);
    return PS_ERROR_NONE;
}

/******************************************************************************/
/* OTHER                                                                      */
/******************************************************************************/

ps_error ps_function_get_tick_count(ps_interpreter *interpreter, const ps_value *value, ps_value *result) // NOSONAR
{
    // NB: interpreter & value parameters are not used
    ((void)(interpreter));
    ((void)value);
    result->type = &ps_system_unsigned;
    clock_t c = clock();
    result->data.u = (ps_unsigned)((c * 1000) / CLOCKS_PER_SEC);
    return PS_ERROR_NONE;
}

// from https://www.cs.yale.edu/homes/aspnes/pinewiki/C(2f)Randomization.html
//   => correct "bias" introduced by modulus operator
static int rand_range_integer(int n)
{
    assert(n > 0);
    int r;
    int limit;

    limit = RAND_MAX - (RAND_MAX % n);
    while ((r = rand()) >= limit) // NOSONAR
        ;

    return r % n;
}

static unsigned int rand_range_unsigned(unsigned int n)
{
    // use rand_range_integer() for small values
    if (n <= RAND_MAX)
    {
        return (unsigned int)rand_range_integer((int)n);
    }
    // use double for larger values
    return (unsigned int)((double)rand() * (double)n / (double)RAND_MAX); // NOSONAR
}

ps_error ps_function_random(ps_interpreter *interpreter, const ps_value *value, ps_value *result)
{
    if (value == NULL)
    {
        // no argument, return random real between 0.0 included and 1.0 excluded
        result->type = &ps_system_real;
        do
        {
            double r = (double)rand() / (double)RAND_MAX; // NOSONAR
            result->data.r = (ps_real)r;
        } while (result->data.r >= 1.0);
    }
    else
    {
        // one argument, return random integer / unsigned
        if (!(ps_value_is_number(value) && !ps_value_is_real(value)))
            return ps_function_return_error_with_message(interpreter, PS_ERROR_EXPECTED_SCALAR,
                                                         "Random: Integer or Unsigned expected, got %s",
                                                         ps_type_definition_get_name(value->type->value->data.t));
        switch (ps_value_get_base(value))
        {
        case PS_TYPE_INTEGER:
            if (value->data.i >= -1 && value->data.i <= 1)
            {
                result->type = &ps_system_integer;
                result->data.i = 0;
            }
            else if (value->data.i < 0)
            {
                result->type = &ps_system_integer;
                result->data.i = (ps_integer)(-rand_range_integer(-value->data.i - 1)); // NOSONAR
            }
            else
            {
                result->type = &ps_system_integer;
                result->data.i = (ps_integer)rand_range_integer(value->data.i); // NOSONAR
            }
            break;
        case PS_TYPE_UNSIGNED:
            if (value->data.u <= 1)
            {
                result->type = &ps_system_unsigned;
                result->data.u = 0;
            }
            else
            {
                result->type = &ps_system_unsigned;
                result->data.u = (ps_unsigned)rand_range_unsigned(value->data.u); // NOSONAR
            }
            break;
        default:
            return PS_ERROR_UNEXPECTED_TYPE;
        }
    }
    return PS_ERROR_NONE;
}
