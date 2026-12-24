/*
    This file is part of the PascalScript Pascal compiler.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <assert.h>
#include <string.h>

#include "ps_array.h"
#include "ps_ast.h"
#include "ps_compiler.h"
#include "ps_executable.h"
#include "ps_functions.h"
#include "ps_parse.h"
#include "ps_parse_assignment.h"
#include "ps_parse_call.h"
#include "ps_parse_executable.h"
#include "ps_parse_expression.h"
#include "ps_parse_read.h"
#include "ps_parse_statement.h"
#include "ps_parse_write.h"
#include "ps_procedures.h"
#include "ps_system.h"
#include "ps_type_definition.h"

/**
 * Parse variable reference:
 *      IDENTIFIER
 * Next steps:
 *  Array access:
 *      IDENTIFIER '[' EXPRESSION [ ',' EXPRESSION ]* ']'
 *  "Namespace" access (System.MaxInt, System.Sin, <Program>.<Variable>, <Procedure>.<Variable>, ...):
 *      IDENTIFIER '.' IDENTIFIER
 *  Pointer dereference:
 *      VARIABLE_REFERENCE '^'
 * "Nested" access (Record.Field.SubField, Array[0].Field, Pointer^.Field, ...):
 *      IDENTIFIER [ '.' IDENTIFIER ]* '.' IDENTIFIER
 */
bool ps_parse_variable_reference(ps_compiler *compiler, ps_ast_block *block, ps_ast_block **owner, ps_symbol **variable,
                                 bool local)
{
    assert(compiler != NULL);
    assert(block != NULL);
    assert(owner != NULL);
    assert(variable != NULL);

    PARSE_BEGIN("EXECUTABLE", "VARIABLE_REFERENCE")
    (void)start_line;
    (void)start_column;

    ps_identifier identifier;
    ps_symbol *symbol;

    // Re-check
    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_IDENTIFIER)
    COPY_IDENTIFIER(identifier)
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    // Non-existing symbol?
    if (!ps_compiler_find_symbol(compiler, block, identifier, local, owner, &symbol))
        RETURN_ERROR(PS_ERROR_SYMBOL_NOT_FOUND);

    // Variable?
    if (symbol->kind != PS_SYMBOL_KIND_VARIABLE)
        RETURN_ERROR(PS_ERROR_EXPECTED_VARIABLE)

    *variable = symbol;

    PARSE_END("OK")
}

static bool ps_parse_argument_type_is_scalar(const ps_type_definition *type_def)
{
    if (type_def == NULL)
        return false;

    if (type_def->type == PS_TYPE_SUBRANGE)
    {
        return type_def->base == PS_TYPE_CHAR || type_def->base == PS_TYPE_INTEGER ||
               type_def->base == PS_TYPE_UNSIGNED;
    }

    return type_def->type == PS_TYPE_CHAR || type_def->type == PS_TYPE_INTEGER || type_def->type == PS_TYPE_UNSIGNED ||
           type_def->type == PS_TYPE_REAL;
}

static bool ps_parse_argument_types_compatible(const ps_type_definition *parameter_type,
                                               const ps_type_definition *argument_type)
{
    if (parameter_type == NULL || argument_type == NULL)
        return false;
    if (parameter_type == argument_type)
        return true;
    if (!ps_parse_argument_type_is_scalar(parameter_type) || !ps_parse_argument_type_is_scalar(argument_type))
        return false;

    ps_value_type parameter_base = parameter_type->base;
    ps_value_type argument_base = argument_type->base;
    if (parameter_base == argument_base)
        return true;

    return (argument_base == PS_TYPE_INTEGER || argument_base == PS_TYPE_UNSIGNED) &&
           (parameter_base == PS_TYPE_INTEGER || parameter_base == PS_TYPE_UNSIGNED || parameter_base == PS_TYPE_REAL);
}

static bool ps_parse_byref_argument(ps_compiler *compiler, ps_ast_block *block, const ps_formal_parameter *parameter,
                                    ps_ast_node *args[PS_PARAMETERS_MAX], int i)
{
    assert(compiler != NULL);
    assert(block != NULL);
    assert(parameter != NULL);
    assert(args != NULL);
    assert(i >= 0 && i < PS_PARAMETERS_MAX);

    PARSE_BEGIN("EXECUTABLE", "BYREF_ARGUMENT")

    ps_ast_block *owner = NULL;
    ps_symbol *variable = NULL;

    if (!ps_parse_variable_reference(compiler, block, &owner, &variable, false))
        TRACE_ERROR("VARIABLE");

    // Check that the variable type matches the parameter type
    const ps_type_definition *variable_type = ps_symbol_get_type_def(variable);
    const ps_type_definition *parameter_type = ps_symbol_get_type_def(parameter->type);
    if (variable_type != parameter_type)
        RETURN_ERROR(PS_ERROR_TYPE_MISMATCH)

    ps_ast_variable *arg = ps_ast_create_variable_simple(start_line, start_column, owner, PS_AST_LVALUE, variable);
    args[i] = (ps_ast_node *)arg;
    if (args[i] == NULL)
    {
        compiler->error = PS_ERROR_OUT_OF_MEMORY;
        TRACE_ERROR("ARGUMENT_BYREF");
    }

    PARSE_END("OK")
}

static bool ps_parse_byval_argument(ps_compiler *compiler, ps_ast_block *block, const ps_formal_parameter *parameter,
                                    ps_ast_node *args[PS_PARAMETERS_MAX], int i)
{
    assert(compiler != NULL);
    assert(block != NULL);
    assert(parameter != NULL);
    assert(args != NULL);
    assert(i >= 0 && i < PS_PARAMETERS_MAX);

    PARSE_BEGIN("EXECUTABLE", "BYVAL_ARGUMENT")

    ps_ast_node *argument = NULL;

    if (!ps_parse_expression(compiler, block, &argument))
        TRACE_ERROR("EXPRESSION")

    // Check that the expression type matches the parameter type
    const ps_type_definition *parameter_type_def = ps_symbol_get_type_def(parameter->type);
    const ps_symbol *argument_type = ps_ast_node_get_type(argument);
    const ps_type_definition *argument_type_def = ps_symbol_get_type_def(argument_type);
    if (!ps_parse_argument_types_compatible(parameter_type_def, argument_type_def))
    {
        ps_compiler_set_message(compiler, "Parameter %s expects %s@%p, got %s@%p (undegned=%p)", parameter->name,
                                ps_type_definition_get_name(parameter_type_def), parameter_type_def,
                                ps_type_definition_get_name(argument_type_def), argument_type_def,
                                ps_system_unsigned.value->data.t);
        RETURN_ERROR(PS_ERROR_TYPE_MISMATCH)
    }
    args[i] = argument;

    PARSE_END("OK")
}

/**
 * Parse actual signature:
 *      '(' [ actual_parameter [ ',' actual_parameter ]* ] ')'
 *      where actual_parameter is:
 *          expression or variable_reference
 */
static bool ps_parse_actual_signature(ps_compiler *compiler, ps_ast_block *block, ps_ast_call **call,
                                      ps_symbol *executable)
{
    assert(compiler != NULL);
    assert(block != NULL);
    assert(call != NULL);
    assert(executable != NULL);

    PARSE_BEGIN("EXECUTABLE", "ACTUAL_SIGNATURE")

    const ps_ast_block *executable_block = ps_symbol_get_executable_block(executable);
    const ps_formal_signature *formal_signature = executable_block->signature;
    const ps_formal_parameter *parameter = NULL;
    int parameter_count = formal_signature->parameter_count;
    int i = 0;
    ps_ast_node *args[PS_PARAMETERS_MAX] = {0};

    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_LEFT_PARENTHESIS)

    // No parameters?
    READ_NEXT_TOKEN_OR_RETURN_FALSE
    if (lexer->current_token.type == PS_TOKEN_RIGHT_PARENTHESIS)
    {
        if (parameter_count > 0)
        {
            ps_compiler_set_error_message(compiler, PS_ERROR_UNEXPECTED_TOKEN,
                                          "Procedure or function %s expects %d parameter%s, got none", executable->name,
                                          parameter_count, parameter_count > 1 ? "s" : "");
            RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
        }
        PARSE_END("NO_PARAMETERS");
    }
    if (parameter_count == 0)
        RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)

    // Parse actual parameters
    do
    {
        parameter = &formal_signature->parameters[i];
        if (parameter->byref)
        {
            if (!ps_parse_byref_argument(compiler, block, parameter, args, i))
                TRACE_ERROR("ARGUMENT_BYREF");
        }
        else
        {
            if (!ps_parse_byval_argument(compiler, block, parameter, args, i))
                TRACE_ERROR("ARGUMENT_BYVAL");
        }
        i += 1;
        if (i >= parameter_count)
        {
            if (lexer->current_token.type != PS_TOKEN_RIGHT_PARENTHESIS)
                RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
            break;
        }
        if (lexer->current_token.type == PS_TOKEN_COMMA)
        {
            READ_NEXT_TOKEN_OR_RETURN_FALSE
            continue;
        }
        if (lexer->current_token.type == PS_TOKEN_RIGHT_PARENTHESIS)
        {
            READ_NEXT_TOKEN_OR_RETURN_FALSE
        }
    } while (true);

    ps_ast_node_kind node_kind =
            executable->kind == PS_SYMBOL_KIND_PROCEDURE ? PS_AST_PROCEDURE_CALL : PS_AST_FUNCTION_CALL;
    *call = ps_ast_create_call(start_line, start_column, node_kind, executable, parameter_count, args, NULL);
    if (*call == NULL)
        RETURN_ERROR(PS_ERROR_OUT_OF_MEMORY)

    PARSE_END("OK")
}

bool ps_parse_procedure_or_function_call_user(ps_compiler *compiler, ps_ast_block *block, ps_ast_call **call,
                                              ps_symbol *executable)
{
    assert(compiler != NULL);
    assert(block != NULL);
    assert(call != NULL);
    assert(executable != NULL);

    PARSE_BEGIN("EXECUTABLE", "PROCEDURE_OR_FUNCTION_CALL_USER")

    if (executable->kind != PS_SYMBOL_KIND_PROCEDURE && executable->kind != PS_SYMBOL_KIND_FUNCTION)
        RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)

    // Parse actual parameters
    if (lexer->current_token.type == PS_TOKEN_LEFT_PARENTHESIS)
    {
        if (!ps_parse_actual_signature(compiler, block, call, executable))
            TRACE_ERROR("SIGNATURE")
        EXPECT_TOKEN_OR_GOTO_CLEANUP(PS_TOKEN_RIGHT_PARENTHESIS)
        READ_NEXT_TOKEN_OR_GOTO_CLEANUP
    }
    else
    {
        // No parameters
        const ps_ast_block *executable_block = ps_symbol_get_executable_block(executable);
        const ps_formal_signature *formal_signature = executable_block->signature;
        if (formal_signature->parameter_count != 0)
            RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
    }
    if (executable->kind == PS_SYMBOL_KIND_PROCEDURE)
    {
        ps_token_type token_type = ps_parser_expect_statement_end_token(compiler->parser);
        if (token_type == PS_TOKEN_NONE)
        {
            compiler->error = PS_ERROR_UNEXPECTED_TOKEN;
            goto cleanup;
        }
    }
    if (*call == NULL)
    {
        // Build AST node for CALL
        ps_ast_node_kind executable_kind =
                executable->kind == PS_SYMBOL_KIND_PROCEDURE ? PS_AST_PROCEDURE_CALL : PS_AST_FUNCTION_CALL;
        *call = ps_ast_create_call(start_line, start_column, executable_kind, executable, 0, NULL, NULL);
        if (*call == NULL)
            GOTO_CLEANUP(PS_ERROR_OUT_OF_MEMORY)
    }

    PARSE_END("OK")

cleanup:
    TRACE_ERROR("CLEANUP")
}

static bool ps_parse_randomize(ps_compiler *compiler, ps_ast_block *block, ps_ast_call **call)
{
    PARSE_BEGIN("EXECUTABLE", "RANDOMIZE")

    ps_ast_node *args[1] = {0};
    uint16_t n_args = 0;

    // Even when Randomize is called without argument, if can be called with parenthesis
    if (lexer->current_token.type == PS_TOKEN_LEFT_PARENTHESIS)
    {
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        if (lexer->current_token.type != PS_TOKEN_RIGHT_PARENTHESIS)
        {
            if (!ps_parse_expression(compiler, block, &args[0]))
                goto cleanup;
            const ps_type_definition *type_def = ps_symbol_get_type_def(ps_ast_node_get_type(args[0]));
            if (type_def == NULL || (type_def->base != PS_TYPE_INTEGER && type_def->base != PS_TYPE_UNSIGNED))
                GOTO_CLEANUP(PS_ERROR_EXPECTED_ORDINAL)
            n_args = 1;
        }
        EXPECT_TOKEN_OR_GOTO_CLEANUP(PS_TOKEN_RIGHT_PARENTHESIS)
        READ_NEXT_TOKEN_OR_GOTO_CLEANUP
    }

    *call = ps_ast_create_call(start_line, start_column, PS_AST_PROCEDURE_CALL, &ps_system_procedure_randomize, n_args,
                               n_args == 0 ? NULL : args, NULL);
    if (*call == NULL)
        GOTO_CLEANUP(PS_ERROR_OUT_OF_MEMORY)

    PARSE_END("OK")

cleanup:
    ps_ast_free_node(args[0]);
    return false;
}

static bool ps_parse_inc_or_dec(ps_compiler *compiler, ps_ast_block *block, ps_symbol *executable, ps_ast_call **call)
{
    PARSE_BEGIN("EXECUTABLE", "INC_OR_DEC")

    ps_ast_node *args[2] = {NULL, NULL};

    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_LEFT_PARENTHESIS)
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    ps_ast_block *owner = NULL;
    ps_symbol *symbol = NULL;
    if (!ps_parse_variable_reference(compiler, block, &owner, &symbol, false))
        TRACE_ERROR("VARIABLE")

    bool ordinal = ps_value_is_ordinal(symbol->value);
    if (ps_value_get_type(symbol->value) == PS_TYPE_ARRAY)
    {
        ps_symbol *item_type = ps_array_get_item_type(symbol);
        const ps_type_definition *item_type_def = ps_symbol_get_type_def(item_type);
        ordinal = item_type_def != NULL && ps_type_definition_is_ordinal(item_type_def);
    }
    if (!ordinal)
    {
        ps_compiler_set_error_message(compiler, PS_ERROR_EXPECTED_ORDINAL, "Expected ordinal variable, got %s",
                                      ps_value_get_type_name(symbol->value));
        RETURN_ERROR(PS_ERROR_EXPECTED_ORDINAL)
    }

    ps_ast_variable *variable = NULL;
    if (ps_value_get_type(symbol->value) == PS_TYPE_ARRAY)
    {
        if (!ps_parse_array_lvalue(compiler, block, owner, symbol, &variable))
            goto cleanup;
    }
    else
    {
        variable = ps_ast_create_variable_simple(start_line, start_column, owner, PS_AST_LVALUE, symbol);
        if (variable == NULL)
            RETURN_ERROR(PS_ERROR_OUT_OF_MEMORY)
    }

    args[0] = (ps_ast_node *)variable;
    uint16_t n_args = 1;
    if (lexer->current_token.type == PS_TOKEN_COMMA)
    {
        READ_NEXT_TOKEN_OR_GOTO_CLEANUP
        if (!ps_parse_expression(compiler, block, &args[1]))
            goto cleanup;
        const ps_symbol *amount_type = ps_ast_node_get_type(args[1]);
        const ps_type_definition *amount_type_def = ps_symbol_get_type_def(amount_type);
        if (amount_type_def == NULL ||
            (amount_type_def->base != PS_TYPE_INTEGER && amount_type_def->base != PS_TYPE_UNSIGNED))
        {
            ps_compiler_set_error_message(compiler, PS_ERROR_UNEXPECTED_TYPE,
                                          "Inc/Dec amount must be integer or unsigned");
            GOTO_CLEANUP(PS_ERROR_UNEXPECTED_TYPE)
        }
        n_args = 2;
    }

    EXPECT_TOKEN_OR_GOTO_CLEANUP(PS_TOKEN_RIGHT_PARENTHESIS)
    READ_NEXT_TOKEN_OR_GOTO_CLEANUP

    *call = ps_ast_create_call(start_line, start_column, PS_AST_PROCEDURE_CALL, executable, n_args, args, NULL);
    if (*call == NULL)
        GOTO_CLEANUP(PS_ERROR_OUT_OF_MEMORY)

    PARSE_END("OK")

cleanup:
    ps_ast_free_node(args[0]);
    ps_ast_free_node(args[1]);
    return false;
}

static bool ps_parse_string_lvalue(ps_compiler *compiler, ps_ast_block *block, ps_ast_node **argument)
{
    PARSE_BEGIN("EXECUTABLE", "STRING_LVALUE")

    ps_ast_block *owner = NULL;
    ps_symbol *symbol = NULL;
    if (!ps_parse_variable_reference(compiler, block, &owner, &symbol, false))
        TRACE_ERROR("VARIABLE")

    bool is_string = ps_value_is_string(symbol->value);
    if (ps_value_get_type(symbol->value) == PS_TYPE_ARRAY)
    {
        const ps_symbol *item_type = ps_array_get_item_type(symbol);
        const ps_type_definition *item_type_def = ps_symbol_get_type_def(item_type);
        is_string = item_type_def != NULL && item_type_def->base == PS_TYPE_STRING;
    }
    if (!is_string)
    {
        ps_compiler_set_error_message(compiler, PS_ERROR_EXPECTED_STRING, "Expected string variable, got %s",
                                      ps_value_get_type_name(symbol->value));
        RETURN_ERROR(PS_ERROR_EXPECTED_STRING)
    }

    ps_ast_variable *variable = NULL;
    if (ps_value_get_type(symbol->value) == PS_TYPE_ARRAY)
    {
        if (!ps_parse_array_lvalue(compiler, block, owner, symbol, &variable))
            TRACE_ERROR("ARRAY")
    }
    else
    {
        variable = ps_ast_create_variable_simple(start_line, start_column, owner, PS_AST_LVALUE, symbol);
        if (variable == NULL)
            RETURN_ERROR(PS_ERROR_OUT_OF_MEMORY)
    }

    *argument = (ps_ast_node *)variable;
    PARSE_END("OK")
}

static bool ps_parse_delete_or_insert(ps_compiler *compiler, ps_ast_block *block, ps_symbol *executable,
                                      ps_ast_call **call)
{
    PARSE_BEGIN("EXECUTABLE", "DELETE_OR_INSERT")

    ps_ast_node *args[3] = {NULL, NULL, NULL};

    EXPECT_TOKEN_OR_GOTO_CLEANUP(PS_TOKEN_LEFT_PARENTHESIS)
    READ_NEXT_TOKEN_OR_GOTO_CLEANUP

    if (executable == &ps_system_procedure_delete)
    {
        if (!ps_parse_string_lvalue(compiler, block, &args[0]))
            goto cleanup;
        EXPECT_TOKEN_OR_GOTO_CLEANUP(PS_TOKEN_COMMA)
        READ_NEXT_TOKEN_OR_GOTO_CLEANUP
        if (!ps_parse_expression(compiler, block, &args[1]))
            goto cleanup;
        EXPECT_TOKEN_OR_GOTO_CLEANUP(PS_TOKEN_COMMA)
        READ_NEXT_TOKEN_OR_GOTO_CLEANUP
        if (!ps_parse_expression(compiler, block, &args[2]))
            goto cleanup;
    }
    else
    {
        if (!ps_parse_expression(compiler, block, &args[0]))
            goto cleanup;
        EXPECT_TOKEN_OR_GOTO_CLEANUP(PS_TOKEN_COMMA)
        READ_NEXT_TOKEN_OR_GOTO_CLEANUP
        if (!ps_parse_string_lvalue(compiler, block, &args[1]))
            goto cleanup;
        EXPECT_TOKEN_OR_GOTO_CLEANUP(PS_TOKEN_COMMA)
        READ_NEXT_TOKEN_OR_GOTO_CLEANUP
        if (!ps_parse_expression(compiler, block, &args[2]))
            goto cleanup;
    }

    EXPECT_TOKEN_OR_GOTO_CLEANUP(PS_TOKEN_RIGHT_PARENTHESIS)
    READ_NEXT_TOKEN_OR_GOTO_CLEANUP

    *call = ps_ast_create_call(start_line, start_column, PS_AST_PROCEDURE_CALL, executable, 3, args, NULL);
    if (*call == NULL)
        GOTO_CLEANUP(PS_ERROR_OUT_OF_MEMORY)

    PARSE_END("OK")

cleanup:
    ps_ast_free_node(args[0]);
    ps_ast_free_node(args[1]);
    ps_ast_free_node(args[2]);
    return false;
}

bool ps_parse_procedure_or_function_call(ps_compiler *compiler, ps_ast_block *block, ps_ast_call **call,
                                         ps_symbol *executable)
{
    PARSE_BEGIN("EXECUTABLE", "PROCEDURE_OR_FUNCTION_CALL")
    (void)start_line;
    (void)start_column;

    if (executable == &ps_system_procedure_write || executable == &ps_system_procedure_writeln ||
        executable == &ps_system_procedure_writestr)
    {
        ps_read_write_mode mode = PS_READ_WRITE_MODE;
        if (executable == &ps_system_procedure_writeln)
            mode = PS_READ_WRITE_MODE_LN;
        if (executable == &ps_system_procedure_writestr)
            mode = PS_READ_WRITE_MODE_STR;
        if (!ps_parse_write_or_writeln_or_writestr(compiler, block, call, mode))
            TRACE_ERROR("WRITE[LN|STR]");
    }
    else if (executable == &ps_system_procedure_read || executable == &ps_system_procedure_readln ||
             executable == &ps_system_procedure_readstr)
    {
        // Read, ReadLn or ReadStr
        ps_read_write_mode mode = PS_READ_WRITE_MODE;
        if (executable == &ps_system_procedure_readln)
            mode = PS_READ_WRITE_MODE_LN;
        else if (executable == &ps_system_procedure_readstr)
            mode = PS_READ_WRITE_MODE_STR;
        if (!ps_parse_read_or_readln_or_readstr(compiler, block, call, mode))
            TRACE_ERROR("READ[LN|STR]");
    }
    else if (executable == &ps_system_procedure_randomize)
    {
        // Randomize has 0 or 1 argument
        if (!ps_parse_randomize(compiler, block, call))
            TRACE_ERROR("RANDOMIZE");
    }
    else if (executable == &ps_system_procedure_inc || executable == &ps_system_procedure_dec)
    {
        // Inc or Dec have 1 or 2 arguments
        if (!ps_parse_inc_or_dec(compiler, block, executable, call))
            TRACE_ERROR("INC_OR_DEC");
    }
    else if (executable == &ps_system_procedure_delete || executable == &ps_system_procedure_insert)
    {
        if (!ps_parse_delete_or_insert(compiler, block, executable, call))
            TRACE_ERROR("DELETE_OR_INSERT");
    }
    else if (executable->system)
    {
        // All other system procedures and functions have 1 argument
        ps_compiler_set_message(compiler, "TODO: call %s", executable->name);
        RETURN_ERROR(PS_ERROR_NOT_IMPLEMENTED)
    }
    // User defined procedure or function call
    else if (!ps_parse_procedure_or_function_call_user(compiler, block, call, executable))
        TRACE_ERROR("USER");

    PARSE_END("OK")
}
