/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <assert.h>
#include <stdio.h>
#include <string.h>

#include "ps_ast.h"
#include "ps_config.h"
#include "ps_executable.h"
#include "ps_execute.h"
#include "ps_execute_expression.h"
#include "ps_execute_read.h"
#include "ps_execute_system.h"
#include "ps_execute_write.h"
#include "ps_functions.h"
#include "ps_interpreter.h"
#include "ps_procedures.h"
#include "ps_symbol.h"
#include "ps_system.h"
#include "ps_value.h"

bool ps_execute_procedure_call_system(ps_interpreter *interpreter, const ps_ast_call *procedure_call)
{
    assert(procedure_call != NULL);
    assert(procedure_call->group == PS_AST_STATEMENT);
    assert(procedure_call->kind == PS_AST_PROCEDURE_CALL);

    PS_AST_DEBUG_EXECUTION(interpreter, PS_DEBUG_VERBOSE, "System procedure: %s with %zu argument%s",
                           procedure_call->executable->name, procedure_call->n_args,
                           procedure_call->n_args > 1 ? "s" : "");

    if (procedure_call->executable == &ps_system_procedure_write ||
        procedure_call->executable == &ps_system_procedure_writeln ||
        procedure_call->executable == &ps_system_procedure_writestr)
    {
        // WRITE or WRITELN procedure: Evaluate and output each argument
        return ps_execute_procedure_write_call(interpreter, procedure_call);
    }

    if (procedure_call->executable == &ps_system_procedure_read ||
        procedure_call->executable == &ps_system_procedure_readln ||
        procedure_call->executable == &ps_system_procedure_readstr)
    {
        return ps_execute_procedure_read_call(interpreter, procedure_call);
    }

    if (procedure_call->executable == &ps_system_procedure_randomize)
    {
        // RANDOMIZE procedure (0 or 1 argument)
        PS_AST_DEBUG_EXECUTION(interpreter, PS_DEBUG_VERBOSE, "System procedure: RANDOMIZE");
        if (procedure_call->n_args == 0)
        {
            return ps_procedure_randomize(interpreter, NULL);
        }
        else if (procedure_call->n_args == 1)
        {
            ps_ast_value arg_value = {.value.allocated = false, .value.type = &ps_system_none, .value.data = {0}};
            if (!ps_evaluate_expression(interpreter, procedure_call->args[0], &arg_value))
                return false;
            PS_AST_DEBUG_EXECUTION(interpreter, PS_DEBUG_VERBOSE, "Argument: %s",
                                   ps_value_get_display_string(&arg_value.value, 0, 0));
            return ps_procedure_randomize(interpreter, &arg_value.value);
        }
        else
            return ps_interpreter_set_error_message(interpreter, PS_ERROR_PARAMETER_COUNT_MISMATCH,
                                                    "RANDOMIZE expects 0 or 1 argument, got %zu",
                                                    procedure_call->n_args);
    }

    if (procedure_call->executable == &ps_system_procedure_inc ||
        procedure_call->executable == &ps_system_procedure_dec)
    {
        PS_AST_DEBUG_EXECUTION(interpreter, PS_DEBUG_VERBOSE, "System procedure: INC or DEC");
        if (procedure_call->n_args >= 1 && procedure_call->n_args <= 2)
        {
            const ps_ast_node *argument = procedure_call->args[0];
            if (argument == NULL || argument->group != PS_AST_GROUP_LVALUE || argument->kind != PS_AST_LVALUE)
                return ps_interpreter_set_error_message(interpreter, PS_ERROR_EXPECTED_VARIABLE,
                                                        "%s argument must be a variable",
                                                        procedure_call->executable->name);
            const ps_ast_variable *variable = (const ps_ast_variable *)argument;
            ps_integer count = 1;
            if (procedure_call->n_args == 2)
            {
                ps_ast_value count_value = {.value.allocated = false, .value.type = &ps_system_none, .value.data = {0}};
                if (!ps_evaluate_expression(interpreter, procedure_call->args[1], &count_value))
                    return false;
                if (ps_value_get_base(&count_value.value) != PS_TYPE_INTEGER)
                    return ps_interpreter_set_error_message(interpreter, PS_ERROR_UNEXPECTED_TYPE,
                                                            "%s count must be an integer",
                                                            procedure_call->executable->name);
                count = count_value.value.data.i;
            }

            while (count != 0)
            {
                bool success = procedure_call->executable == &ps_system_procedure_inc
                                       ? (count > 0 ? ps_procedure_inc(interpreter, variable)
                                                    : ps_procedure_dec(interpreter, variable))
                                       : (count > 0 ? ps_procedure_dec(interpreter, variable)
                                                    : ps_procedure_inc(interpreter, variable));
                if (!success)
                    return false;
                count += count > 0 ? -1 : 1;
            }
            return true;
        }
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_PARAMETER_COUNT_MISMATCH,
                                                "%s expects 1 or 2 arguments, got %zu",
                                                procedure_call->executable->name, procedure_call->n_args);
    }

    if (procedure_call->executable == &ps_system_procedure_delete ||
        procedure_call->executable == &ps_system_procedure_insert)
    {
        if (procedure_call->n_args != 3)
            return ps_interpreter_set_error_message(interpreter, PS_ERROR_PARAMETER_COUNT_MISMATCH,
                                                    "%s expects 3 arguments, got %zu", procedure_call->executable->name,
                                                    procedure_call->n_args);

        ps_ast_value arg1 = {.value.allocated = false, .value.type = &ps_system_none, .value.data = {0}};
        ps_ast_value arg2 = {.value.allocated = false, .value.type = &ps_system_none, .value.data = {0}};
        ps_ast_value arg3 = {.value.allocated = false, .value.type = &ps_system_none, .value.data = {0}};

        if (procedure_call->executable == &ps_system_procedure_delete)
        {
            const ps_ast_node *argument = procedure_call->args[0];
            if (argument == NULL || argument->group != PS_AST_GROUP_LVALUE || argument->kind != PS_AST_LVALUE)
                return ps_interpreter_set_error_message(interpreter, PS_ERROR_EXPECTED_VARIABLE,
                                                        "Delete: String variable expected");
            if (!ps_evaluate_expression(interpreter, procedure_call->args[1], &arg2) ||
                !ps_evaluate_expression(interpreter, procedure_call->args[2], &arg3))
                return false;
            return ps_procedure_delete(interpreter, (const ps_ast_variable *)argument, &arg2.value, &arg3.value);
        }

        if (!ps_evaluate_expression(interpreter, procedure_call->args[0], &arg1))
            return false;
        const ps_ast_node *argument = procedure_call->args[1];
        if (argument == NULL || argument->group != PS_AST_GROUP_LVALUE || argument->kind != PS_AST_LVALUE)
            return ps_interpreter_set_error_message(interpreter, PS_ERROR_EXPECTED_VARIABLE,
                                                    "Insert: String variable expected");
        if (!ps_evaluate_expression(interpreter, procedure_call->args[2], &arg3))
            return false;
        return ps_procedure_insert(interpreter, &arg1.value, (const ps_ast_variable *)argument, &arg3.value);
    }

    // ???
    return ps_interpreter_set_error_message(interpreter, PS_ERROR_NOT_IMPLEMENTED, "%s not implemented yet",
                                            procedure_call->executable->name);
}

static bool ps_execute_function_call_system_random(ps_interpreter *interpreter, const ps_ast_call *function_call,
                                                   ps_ast_value *result)
{
    if (function_call->n_args == 0)
    {
        ps_error error = ps_function_random(interpreter, NULL, &result->value);
        if (error != PS_ERROR_NONE)
            return ps_interpreter_set_error_message(interpreter, error, "RANDOM function failed");
        return true;
    }

    if (function_call->n_args == 1)
    {
        ps_ast_value ast_value = {.group = PS_AST_EXPRESSION,
                                  .kind = PS_AST_LITERAL_VALUE,
                                  .value = {.allocated = false, .type = &ps_system_none, .data = {0}}};
        if (!ps_evaluate_expression(interpreter, function_call->args[0], &ast_value))
            return false;
        ps_error error = ps_function_random(interpreter, &ast_value.value, &result->value);
        if (error != PS_ERROR_NONE)
            return ps_interpreter_set_error_message(interpreter, error, "RANDOM(X) function failed");
        return true;
    }

    return ps_interpreter_set_error_message(interpreter, PS_ERROR_TOO_MANY_ARGUMENTS,
                                            "RANDOM function expects 0 or 1 argument");
}

static bool ps_execute_function_call_system_get_tick_count(ps_interpreter *interpreter,
                                                           const ps_ast_call *function_call, ps_ast_value *result)
{
    (void)function_call;

    ps_error error = ps_function_get_tick_count(interpreter, NULL, &result->value);
    if (error != PS_ERROR_NONE)
        return false;

    return true;
}

static bool ps_execute_function_call_system_concat(ps_interpreter *interpreter, const ps_ast_call *function_call,
                                                   ps_ast_value *result)
{
    ps_ast_value arg_values[PS_PARAMETERS_MAX] = {0};
    const ps_value *values[PS_PARAMETERS_MAX] = {0};

    for (uint16_t i = 0; i < function_call->n_args; i++)
    {
        arg_values[i].group = PS_AST_EXPRESSION;
        arg_values[i].kind = PS_AST_LITERAL_VALUE;
        arg_values[i].value.allocated = false;
        arg_values[i].value.type = &ps_system_none;
        if (!ps_evaluate_expression(interpreter, function_call->args[i], &arg_values[i]))
            return false;
        values[i] = &arg_values[i].value;
    }

    ps_error error = ps_function_concat(interpreter, values, function_call->n_args, &result->value);
    return PS_ERROR_NONE == error;
}

static bool ps_execute_function_call_system_2arg(ps_interpreter *interpreter, const ps_ast_call *function_call,
                                                 ps_ast_value *result)
{
    assert(function_call != NULL);
    assert(function_call->group == PS_AST_EXPRESSION);
    assert(function_call->kind == PS_AST_FUNCTION_CALL);
    assert(function_call->n_args == 2);
    assert(function_call->executable == &ps_system_function_power ||
           function_call->executable == &ps_system_function_logn ||
           function_call->executable == &ps_system_function_pos);

    ps_ast_value arg1 = {.group = PS_AST_EXPRESSION,
                         .kind = PS_AST_LITERAL_VALUE,
                         .value = {.allocated = false, .type = &ps_system_none, .data = {0}}};
    if (!ps_evaluate_expression(interpreter, function_call->args[0], &arg1))
        return false;

    ps_ast_value arg2 = {.group = PS_AST_EXPRESSION,
                         .kind = PS_AST_LITERAL_VALUE,
                         .value = {.allocated = false, .type = &ps_system_none, .data = {0}}};
    if (!ps_evaluate_expression(interpreter, function_call->args[1], &arg2))
        return false;

    ps_error error = PS_ERROR_NONE;
    if (function_call->executable == &ps_system_function_power)
        error = ps_function_power(interpreter, &arg1.value, &arg2.value, &result->value);
    else if (function_call->executable == &ps_system_function_logn)
        error = ps_function_logn(interpreter, &arg1.value, &arg2.value, &result->value);
    else if (function_call->executable == &ps_system_function_pos)
        error = ps_function_pos(interpreter, &arg1.value, &arg2.value, &result->value);

    return PS_ERROR_NONE == error;
}

static bool ps_execute_function_call_system_3arg(ps_interpreter *interpreter, const ps_ast_call *function_call,
                                                 ps_ast_value *result)
{
    assert(function_call != NULL);
    assert(function_call->group == PS_AST_EXPRESSION);
    assert(function_call->kind == PS_AST_FUNCTION_CALL);
    assert(function_call->n_args == 3);
    assert(function_call->executable == &ps_system_function_copy);

    ps_ast_value arg1 = {.group = PS_AST_EXPRESSION,
                         .kind = PS_AST_LITERAL_VALUE,
                         .value = {.allocated = false, .type = &ps_system_none, .data = {0}}};
    ps_ast_value arg2 = {.group = PS_AST_EXPRESSION,
                         .kind = PS_AST_LITERAL_VALUE,
                         .value = {.allocated = false, .type = &ps_system_none, .data = {0}}};
    ps_ast_value arg3 = {.group = PS_AST_EXPRESSION,
                         .kind = PS_AST_LITERAL_VALUE,
                         .value = {.allocated = false, .type = &ps_system_none, .data = {0}}};
    if (!ps_evaluate_expression(interpreter, function_call->args[0], &arg1) ||
        !ps_evaluate_expression(interpreter, function_call->args[1], &arg2) ||
        !ps_evaluate_expression(interpreter, function_call->args[2], &arg3))
        return false;

    ps_error error = ps_function_copy(interpreter, &arg1.value, &arg2.value, &arg3.value, &result->value);
    return PS_ERROR_NONE == error;
}

static bool ps_execute_function_call_system_1arg(ps_interpreter *interpreter, const ps_ast_call *function_call,
                                                 ps_ast_value *result)
{
    if (function_call->n_args != 1)
        return ps_interpreter_set_error_message(interpreter, PS_ERROR_TOO_MANY_ARGUMENTS,
                                                "Function %s expects 1 argument", function_call->executable->name);
    if (function_call->executable->value->data.x->kind == PS_EXECUTABLE_FUNC_1ARG_S)
    {
        const ps_ast_variable *argument = (const ps_ast_variable *)function_call->args[0];
        if (argument == NULL || argument->kind != PS_AST_RVALUE || argument->variable == NULL)
            return ps_interpreter_set_error_message(interpreter, PS_ERROR_UNEXPECTED_AST_NODE,
                                                    "Function %s expects a symbolic argument",
                                                    function_call->executable->name);
        ps_error error =
                ps_function_exec_1arg_s(interpreter, function_call->executable, argument->variable, &result->value);
        return error == PS_ERROR_NONE ? true : ps_interpreter_return_false(interpreter, error);
    }
    // Evaluate argument
    ps_ast_value ast_value = {.group = PS_AST_EXPRESSION,
                              .kind = PS_AST_LITERAL_VALUE,
                              .value = {.allocated = false, .type = &ps_system_none, .data = {0}}};
    if (!ps_evaluate_expression(interpreter, function_call->args[0], &ast_value))
        return false;
    // Call function with argument
    ps_function_1arg_v function = function_call->executable->value->data.x->func_1arg_v;
    ps_error error = function(interpreter, &ast_value.value, &result->value);
    return PS_ERROR_NONE == error;
}

bool ps_execute_function_call_system(ps_interpreter *interpreter, const ps_ast_call *function_call,
                                     ps_ast_value *result)
{
    assert(function_call != NULL);
    assert(function_call->group == PS_AST_EXPRESSION);
    assert(function_call->kind == PS_AST_FUNCTION_CALL);
    assert(function_call->executable->system);

    PS_AST_DEBUG_EXECUTION(interpreter, PS_DEBUG_VERBOSE, "SYSTEM FUNCTION CALL %s", function_call->executable->name);

    // Concat has a variable number of string arguments
    if (function_call->executable == &ps_system_function_concat)
        return ps_execute_function_call_system_concat(interpreter, function_call, result);

    // Random can have 0 or 1 argument
    if (function_call->executable == &ps_system_function_random)
        return ps_execute_function_call_system_random(interpreter, function_call, result);

    // GetTickCount has no argument
    if (function_call->executable == &ps_system_function_get_tick_count)
        return ps_execute_function_call_system_get_tick_count(interpreter, function_call, result);

    // Power, logn & pos have 2 arguments
    if (function_call->executable == &ps_system_function_power ||
        function_call->executable == &ps_system_function_logn || function_call->executable == &ps_system_function_pos)
        return ps_execute_function_call_system_2arg(interpreter, function_call, result);

    // Copy has 3 arguments
    if (function_call->executable == &ps_system_function_copy)
        return ps_execute_function_call_system_3arg(interpreter, function_call, result);

    // All other system functions have 1 argument
    return ps_execute_function_call_system_1arg(interpreter, function_call, result);
}
