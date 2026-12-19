/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2025 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <assert.h>
#include <stdarg.h>
#include <stdio.h>

#include "ps_ast.h"
#include "ps_executable.h"
#include "ps_functions.h"
#include "ps_functions_internal.h"
#include "ps_interpreter.h"
#include "ps_symbol_table.h"
#include "ps_system.h"

/******************************************************************************/
/* STANDARD FUNCTIONS                                                         */
/******************************************************************************/

/* NB: functions with a NULL return type are special cases and must be referenced in ps_ast_function_call_get_type() */

/* clang-format off */

PS_SYSTEM_FUNCTION(abs           , "ABS"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_abs           , NULL                )
PS_SYSTEM_FUNCTION(arctan        , "ARCTAN"      , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_arctan        , &ps_system_real     )
PS_SYSTEM_FUNCTION(chr           , "CHR"         , PS_EXECUTABLE_FUNC_1ARG_V, .func_1arg_v, &ps_function_chr           , &ps_system_char     )
PS_SYSTEM_FUNCTION(concat        , "CONCAT"      , PS_EXECUTABLE_FUNC_VARG_V, .func_varg_v, &ps_function_concat        , &ps_system_string   )
PS_SYSTEM_FUNCTION(copy          , "COPY"        , PS_EXECUTABLE_FUNC_3ARG_V, .func_3arg_v, &ps_function_copy          , &ps_system_string   )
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
    ADD_SYSTEM_SYMBOL(ps_system_function_concat)
    ADD_SYSTEM_SYMBOL(ps_system_function_copy)
    ADD_SYSTEM_SYMBOL(ps_system_function_length)
    ADD_SYSTEM_SYMBOL(ps_system_function_pos)
    ADD_SYSTEM_SYMBOL(ps_system_function_lowercase)
    ADD_SYSTEM_SYMBOL(ps_system_function_uppercase)
    // System
    ADD_SYSTEM_SYMBOL(ps_system_function_get_tick_count)
    ADD_SYSTEM_SYMBOL(ps_system_function_random)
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
