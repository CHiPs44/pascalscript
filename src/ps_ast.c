/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "ps_array.h"
#include "ps_ast.h"
#include "ps_ast_debug.h"
#include "ps_executable.h"
#include "ps_functions.h"
#include "ps_memory.h"
#include "ps_signature.h"
#include "ps_system.h"
#include "ps_type_definition.h"

// =============================================================================
// ps_ast_node
// =============================================================================

bool ps_ast_node_check_group(const ps_ast_node *node, ps_ast_node_group expected_group)
{
    assert(node != NULL);

    if (node->group != expected_group)
    {
        ps_ast_debug_line(0, "Error: expected AST node group %s but got %s\n",
                          ps_ast_node_get_group_name(expected_group), ps_ast_node_get_group_name(node->group));
        return false;
    }

    return true;
}

bool ps_ast_node_check_kind(const ps_ast_node *node, ps_ast_node_kind expected_kind)
{
    assert(node != NULL);

    if (node->kind != expected_kind)
    {
        ps_ast_debug_line(0, "Error: expected AST node kind %s but got %s\n", ps_ast_node_get_kind_name(expected_kind),
                          ps_ast_node_get_kind_name(node->kind));
        return false;
    }

    return true;
}

ps_ast_node *ps_ast_create_node(uint16_t line, uint16_t column, ps_ast_node_group group, ps_ast_node_kind kind,
                                size_t size)
{
    ps_ast_node *node = ps_memory_malloc(PS_MEMORY_AST, size);
    if (node == NULL)
        return NULL;
    memset(node, 0, size);
    node->line = line;
    node->column = column;
    node->group = group;
    node->kind = kind;
    return node;
}

ps_ast_node *ps_ast_free_node(ps_ast_node *node)
{
    ps_ast_variable *variable = NULL;

    if (node == NULL)
        return NULL;

    switch (node->kind)
    {
    case PS_AST_KIND_UNKNOWN:
        ps_memory_free(PS_MEMORY_AST, node);
        return NULL;
    case PS_AST_PROGRAM:
    case PS_AST_PROCEDURE:
    case PS_AST_FUNCTION:
    case PS_AST_UNIT:
        return ps_ast_free_block((ps_ast_block *)node);
    case PS_AST_STATEMENT_LIST:
        return ps_ast_free_statement_list((ps_ast_statement_list *)node);
    case PS_AST_ASSIGNMENT:
        return ps_ast_free_assignment((ps_ast_assignment *)node);
    case PS_AST_IF:
        return ps_ast_free_if((ps_ast_if *)node);
    case PS_AST_CASE:
        return NULL; // *FUTURE* implement ps_ast_free_case
    case PS_AST_WHILE:
        return ps_ast_free_while((ps_ast_while *)node);
    case PS_AST_REPEAT:
        return ps_ast_free_repeat((ps_ast_repeat *)node);
    case PS_AST_FOR:
        return ps_ast_free_for((ps_ast_for *)node);
    case PS_AST_UNARY_OPERATION:
        return ps_ast_free_unary_operation((ps_ast_unary_operation *)node);
    case PS_AST_BINARY_OPERATION:
        return ps_ast_free_binary_operation((ps_ast_binary_operation *)node);
    case PS_AST_LITERAL_VALUE:
        return ps_ast_free_value((ps_ast_value *)node);
    case PS_AST_PROCEDURE_CALL:
    case PS_AST_FUNCTION_CALL:
        return ps_ast_free_call((ps_ast_call *)node);
    case PS_AST_RVALUE:
    case PS_AST_LVALUE:
        variable = (ps_ast_variable *)node;
        return ps_ast_free_variable(variable);
    }

    return NULL;
}

static inline ps_symbol *ps_ast_function_call_get_argument_type(const ps_ast_call *function_call)
{
    return ps_ast_node_get_type(function_call->args[0]);
}

static inline ps_symbol *ps_ast_function_call_get_high_low_type(const ps_ast_call *function_call)
{
    const ps_ast_variable *argument = (const ps_ast_variable *)function_call->args[0];
    if (argument == NULL || argument->kind != PS_AST_RVALUE || argument->variable == NULL)
        return NULL;

    const ps_type_definition *type_def = ps_symbol_get_type_def(argument->variable);
    ps_symbol *type = argument->variable;
    if (type_def == NULL)
        return NULL;

    if (type_def->type == PS_TYPE_ARRAY)
    {
        if (type_def->def.a.dimensions < 1)
            return NULL;
        type = type_def->def.a.subranges[0];
        type_def = ps_symbol_get_type_def(type);
        if (type_def == NULL)
            return NULL;
    }

    if (type_def->type == PS_TYPE_SUBRANGE)
    {
        switch (type_def->base)
        {
        case PS_TYPE_CHAR:
            return &ps_system_char;
        case PS_TYPE_INTEGER:
            return &ps_system_integer;
        case PS_TYPE_UNSIGNED:
            return &ps_system_unsigned;
        default:
            break;
        }
    }

    return type;
}

static inline ps_symbol *ps_ast_function_call_get_system_type(const ps_ast_call *function_call)
{
    ps_symbol *function = function_call->executable;

    if (function->value->data.x->return_type != NULL)
        return function->value->data.x->return_type;

    if (function == &ps_system_function_random)
        return function_call->n_args > 0 ? &ps_system_unsigned : &ps_system_real;

    if (function == &ps_system_function_abs || function == &ps_system_function_even ||
        function == &ps_system_function_odd || function == &ps_system_function_succ ||
        function == &ps_system_function_pred)
        return ps_ast_function_call_get_argument_type(function_call);

    if (function == &ps_system_function_high || function == &ps_system_function_low)
        return ps_ast_function_call_get_high_low_type(function_call);

    return NULL;
}

static inline ps_symbol *ps_ast_function_call_get_user_type(const ps_symbol *function)
{
    if (function == NULL || function->value == NULL || function->value->data.x == NULL ||
        function->value->data.x->block == NULL || function->value->data.x->block->signature == NULL ||
        function->value->data.x->block->signature->result_type == NULL)
        return NULL;

    return function->value->data.x->block->signature->result_type;
}

static inline ps_symbol *ps_ast_function_call_get_type(const ps_ast_call *function_call)
{
    assert(function_call != NULL);

    const ps_symbol *function = function_call->executable;
    if (function->system)
        return ps_ast_function_call_get_system_type(function_call);

    return ps_ast_function_call_get_user_type(function);
}

/**
 * @brief Extract type from an AST node
 * @param node The AST node to extract type from
 * @return The symbol representing the type, or NULL if type cannot be determined
 */
ps_symbol *ps_ast_node_get_type(const ps_ast_node *node)
{
    const ps_ast_value *ast_value = NULL;
    const ps_ast_variable *ast_variable = NULL;
    const ps_symbol *variable = NULL;

    if (node == NULL)
        return NULL;
    switch (node->kind)
    {
    case PS_AST_LITERAL_VALUE:
        ast_value = (const ps_ast_value *)node;
        ps_value value = ast_value->value;
        return value.type;
    case PS_AST_RVALUE:
    case PS_AST_LVALUE:
        ast_variable = (const ps_ast_variable *)node;
        variable = ast_variable->variable;
        if (ast_variable->dimensions == 0)
            return variable->kind == PS_SYMBOL_KIND_TYPE_DEFINITION ? (ps_symbol *)variable : variable->value->type;
        else
            return ps_array_get_item_type(variable);
    case PS_AST_UNARY_OPERATION:
        return ((const ps_ast_unary_operation *)node)->result_type;
    case PS_AST_BINARY_OPERATION:
        return ((const ps_ast_binary_operation *)node)->result_type;
    case PS_AST_FUNCTION_CALL:
        return ps_ast_function_call_get_type((const ps_ast_call *)node);
    default:
        return NULL;
    }
}

// =============================================================================
// PS_AST_BLOCK: PROGRAM, PROCEDURE, FUNCTION, UNIT
// =============================================================================

ps_ast_block *ps_ast_create_block(uint16_t line, uint16_t column, ps_ast_block *parent, ps_ast_node_kind kind,
                                  const ps_char *name, ps_symbol_table *symbols)
{
    static uint32_t block_id = 0;

    assert(kind == PS_AST_PROGRAM || kind == PS_AST_PROCEDURE || kind == PS_AST_FUNCTION || kind == PS_AST_UNIT);
    assert(name == NULL || (strlen((const char *)name) > 0 && strlen((const char *)name) < PS_IDENTIFIER_SIZE));

    ps_ast_block *block = (ps_ast_block *)ps_ast_create_node(line, column, PS_AST_BLOCK, kind, sizeof(ps_ast_block));
    if (block == NULL)
        return NULL;
    memset(block->name, 0, sizeof(block->name));
    if (name == NULL)
        snprintf((char *)block->name, PS_IDENTIFIER_SIZE, "BLOCK#%08x", ++block_id);
    else
        snprintf((char *)block->name, PS_IDENTIFIER_SIZE, "%s", name);
    block->parent = parent;
    block->symbols = symbols != NULL ? symbols : ps_symbol_table_alloc(0, 0);
    block->signature = NULL;
    block->n_vars = 0;
    block->statement_list = NULL;

    return block;
}

ps_ast_node *ps_ast_free_block(ps_ast_block *block)
{
    assert(block != NULL);
    assert(block->kind == PS_AST_PROGRAM || block->kind == PS_AST_PROCEDURE || block->kind == PS_AST_FUNCTION ||
           block->kind == PS_AST_UNIT);

    if (block->signature != NULL)
        ps_formal_signature_free(block->signature);
    if (block->symbols != NULL)
        ps_symbol_table_free(block->symbols);
    if (block->statement_list != NULL)
        ps_ast_free_statement_list(block->statement_list);
    ps_memory_free(PS_MEMORY_AST, block);

    return NULL;
}

// =============================================================================
// PS_AST_STATEMENT_LIST
// =============================================================================

ps_ast_statement_list *ps_ast_create_statement_list(uint16_t line, uint16_t column, int count)
{
    assert(count >= 0);

    ps_ast_statement_list *statement_list = (ps_ast_statement_list *)ps_ast_create_node(
            line, column, PS_AST_STATEMENT, PS_AST_STATEMENT_LIST, sizeof(ps_ast_statement_list));
    if (statement_list == NULL)
        return NULL;
    statement_list->count = count;
    if (count > 0)
    {
        statement_list->statements = ps_memory_calloc(PS_MEMORY_AST, count, sizeof(ps_ast_node *));
        if (statement_list->statements == NULL)
        {
            ps_memory_free(PS_MEMORY_AST, statement_list);
            return NULL;
        }
    }

    return statement_list;
}

ps_ast_node *ps_ast_free_statement_list(ps_ast_statement_list *statement_list)
{
    assert(statement_list != NULL);
    assert(statement_list->kind == PS_AST_STATEMENT_LIST);

    for (int i = 0; i < statement_list->count; i++)
        statement_list->statements[i] = ps_ast_free_node(statement_list->statements[i]);
    ps_memory_free(PS_MEMORY_AST, statement_list->statements);
    ps_memory_free(PS_MEMORY_AST, statement_list);

    return NULL;
}

// =============================================================================
// PS_AST_ASSIGNMENT
// =============================================================================

ps_ast_assignment *ps_ast_create_assignment(uint16_t line, uint16_t column, ps_ast_variable *lvalue,
                                            ps_ast_node *rvalue)
{
    assert(lvalue != NULL && ps_ast_node_check_group((ps_ast_node *)lvalue, PS_AST_GROUP_LVALUE));
    assert(rvalue != NULL && ps_ast_node_check_group((ps_ast_node *)rvalue, PS_AST_EXPRESSION));

    ps_ast_assignment *assignment = (ps_ast_assignment *)ps_ast_create_node(
            line, column, PS_AST_STATEMENT, PS_AST_ASSIGNMENT, sizeof(ps_ast_assignment));
    if (assignment == NULL)
        return NULL;
    assignment->lvalue = lvalue;
    assignment->expression = rvalue;

    return assignment;
}

ps_ast_node *ps_ast_free_assignment(ps_ast_assignment *assignment)
{
    assert(assignment != NULL);
    assert(assignment->kind == PS_AST_ASSIGNMENT);

    assignment->lvalue = (ps_ast_variable *)ps_ast_free_variable(assignment->lvalue);
    assignment->expression = ps_ast_free_node(assignment->expression);
    ps_memory_free(PS_MEMORY_AST, assignment);

    return NULL;
}

// =============================================================================
// PS_AST_IF: IF ... THEN ... ELSE ...
// =============================================================================

ps_ast_if *ps_ast_create_if(uint16_t line, uint16_t column, ps_ast_node *condition, ps_ast_statement_list *then_branch,
                            ps_ast_statement_list *else_branch)
{
    assert(condition != NULL && ps_ast_node_check_group(condition, PS_AST_EXPRESSION));
    assert(then_branch != NULL && ps_ast_node_check_group((ps_ast_node *)then_branch, PS_AST_STATEMENT));
    assert(else_branch == NULL || ps_ast_node_check_group((ps_ast_node *)else_branch, PS_AST_STATEMENT));

    ps_ast_if *if_statement =
            (ps_ast_if *)ps_ast_create_node(line, column, PS_AST_STATEMENT, PS_AST_IF, sizeof(ps_ast_if));
    if (if_statement == NULL)
        return NULL;
    if_statement->condition = condition;
    if_statement->then_branch = then_branch;
    if_statement->else_branch = else_branch;

    return if_statement;
}

ps_ast_node *ps_ast_free_if(ps_ast_if *if_statement)
{
    assert(if_statement != NULL);
    assert(if_statement->kind == PS_AST_IF);

    if_statement->condition = ps_ast_free_node(if_statement->condition);
    if_statement->then_branch = (ps_ast_statement_list *)ps_ast_free_statement_list(if_statement->then_branch);
    if (if_statement->else_branch != NULL)
        if_statement->else_branch = (ps_ast_statement_list *)ps_ast_free_statement_list(if_statement->else_branch);
    ps_memory_free(PS_MEMORY_AST, if_statement);

    return NULL;
}

// =============================================================================
// PS_AST_WHILE: WHILE ... DO ...
// =============================================================================

ps_ast_while *ps_ast_create_while(uint16_t line, uint16_t column, ps_ast_node *condition, ps_ast_statement_list *body)
{
    assert(condition != NULL && ps_ast_node_check_group(condition, PS_AST_EXPRESSION));
    assert(body != NULL && ps_ast_node_check_group((ps_ast_node *)body, PS_AST_STATEMENT));

    ps_ast_while *while_statement =
            (ps_ast_while *)ps_ast_create_node(line, column, PS_AST_STATEMENT, PS_AST_WHILE, sizeof(ps_ast_while));
    if (while_statement == NULL)
        return NULL;
    while_statement->condition = condition;
    while_statement->body = body;

    return while_statement;
}

ps_ast_node *ps_ast_free_while(ps_ast_while *while_statement)
{
    assert(while_statement != NULL);
    assert(while_statement->kind == PS_AST_WHILE);

    while_statement->condition = ps_ast_free_node(while_statement->condition);
    while_statement->body = (ps_ast_statement_list *)ps_ast_free_statement_list(while_statement->body);
    ps_memory_free(PS_MEMORY_AST, while_statement);

    return NULL;
}

// =============================================================================
// PS_AST_REPEAT: REPEAT ... UNTIL ...
// =============================================================================

ps_ast_repeat *ps_ast_create_repeat(uint16_t line, uint16_t column, ps_ast_statement_list *body, ps_ast_node *condition)
{
    assert(body != NULL && ps_ast_node_check_group((ps_ast_node *)body, PS_AST_STATEMENT));
    assert(condition != NULL && ps_ast_node_check_group(condition, PS_AST_EXPRESSION));

    ps_ast_repeat *repeat_statement =
            (ps_ast_repeat *)ps_ast_create_node(line, column, PS_AST_STATEMENT, PS_AST_REPEAT, sizeof(ps_ast_repeat));
    if (repeat_statement == NULL)
        return NULL;
    repeat_statement->body = body;
    repeat_statement->condition = condition;

    return repeat_statement;
}

ps_ast_node *ps_ast_free_repeat(ps_ast_repeat *repeat_statement)
{
    assert(repeat_statement != NULL);
    assert(repeat_statement->kind == PS_AST_REPEAT);

    repeat_statement->body = (ps_ast_statement_list *)ps_ast_free_statement_list(repeat_statement->body);
    repeat_statement->condition = ps_ast_free_node(repeat_statement->condition);
    ps_memory_free(PS_MEMORY_AST, repeat_statement);

    return NULL;
}

// =============================================================================
// PS_AST_FOR: FOR ... := ... TO/DOWNTO ... DO ...
// =============================================================================

ps_ast_for *ps_ast_create_for(uint16_t line, uint16_t column, ps_ast_variable *variable, ps_ast_node *start,
                              ps_ast_node *end, bool downto, ps_ast_statement_list *body)
{
    assert(variable != NULL);
    assert(ps_ast_node_check_kind((ps_ast_node *)variable, PS_AST_LVALUE));
    assert(start != NULL && ps_ast_node_check_group((ps_ast_node *)start, PS_AST_EXPRESSION));
    assert(end != NULL && ps_ast_node_check_group((ps_ast_node *)end, PS_AST_EXPRESSION));
    assert(body != NULL && ps_ast_node_check_group((ps_ast_node *)body, PS_AST_STATEMENT));

    ps_ast_for *for_statement =
            (ps_ast_for *)ps_ast_create_node(line, column, PS_AST_STATEMENT, PS_AST_FOR, sizeof(ps_ast_for));
    if (for_statement == NULL)
        return NULL;
    for_statement->variable = variable;
    for_statement->start = start;
    for_statement->end = end;
    for_statement->downto = downto;
    for_statement->body = body;

    return for_statement;
}

ps_ast_node *ps_ast_free_for(ps_ast_for *for_statement)
{
    assert(for_statement != NULL);
    assert(for_statement->kind == PS_AST_FOR);

    for_statement->variable = (ps_ast_variable *)ps_ast_free_variable(for_statement->variable);
    for_statement->start = ps_ast_free_node(for_statement->start);
    for_statement->end = ps_ast_free_node(for_statement->end);
    for_statement->body = (ps_ast_statement_list *)ps_ast_free_statement_list(for_statement->body);
    ps_memory_free(PS_MEMORY_AST, for_statement);

    return NULL;
}

// =============================================================================
// PS_AST_CALL: PROCEDURE or FUNCTION CALL
// =============================================================================

ps_ast_call *ps_ast_create_call(uint16_t line, uint16_t column, ps_ast_node_kind kind, ps_symbol *executable,
                                uint16_t n_args, ps_ast_node *args[], const ps_ast_format formats[])
{
    assert(kind == PS_AST_PROCEDURE_CALL || kind == PS_AST_FUNCTION_CALL);
    assert(executable != NULL);
    assert(n_args == 0 || args != NULL);

    ps_ast_node_group group = kind == PS_AST_PROCEDURE_CALL ? PS_AST_STATEMENT : PS_AST_EXPRESSION;
    ps_ast_call *call = (ps_ast_call *)ps_ast_create_node(line, column, group, kind, sizeof(ps_ast_call));
    if (call == NULL)
        return NULL;
    call->executable = executable;
    call->n_args = n_args;
    call->args = NULL;
    call->formats = NULL;
    if (n_args > 0)
    {
        call->args = ps_memory_calloc(PS_MEMORY_AST, n_args, sizeof(ps_ast_node *));
        if (call->args == NULL)
            return (ps_ast_call *)ps_ast_free_call(call);
        memcpy(call->args, args, n_args * sizeof(ps_ast_node *));
        if (formats != NULL)
        {
            call->formats = ps_memory_calloc(PS_MEMORY_AST, n_args, sizeof(ps_ast_format));
            if (call->formats == NULL)
                return (ps_ast_call *)ps_ast_free_call(call);
            memcpy(call->formats, formats, n_args * sizeof(ps_ast_format));
        }
    }

    return call;
}

ps_ast_node *ps_ast_free_call(ps_ast_call *call)
{
    assert(call != NULL);
    assert(call->kind == PS_AST_PROCEDURE_CALL || call->kind == PS_AST_FUNCTION_CALL);

    if (call->args != NULL)
    {
        for (int i = 0; i < call->n_args; i++)
            ps_ast_free_node(call->args[i]);
        ps_memory_free(PS_MEMORY_AST, call->args);
    }
    if (call->formats != NULL)
        ps_memory_free(PS_MEMORY_AST, call->formats);
    ps_memory_free(PS_MEMORY_AST, call);

    return NULL;
}

// =============================================================================
// PS_AST_UNARY_OPERATION: - ... or NOT ...
// =============================================================================

/**
 * Get result type of unary operation
 * @see doc/type-rules.md
 */
ps_symbol *ps_ast_unary_operation_get_result_type(ps_operator_unary operator, const ps_ast_node *operand)
{
    assert(operand != NULL);

    ps_symbol *operand_type = ps_ast_node_get_type(operand);
    if (operand_type == NULL)
        return NULL;
    ps_value value = {.allocated = false, .type = operand_type, .data = {0}};
    ps_value_type type = ps_value_get_type(&value);
    ps_value_type base = ps_value_get_base(&value);

    // NOT B => B
    if (operator == PS_OP_NOT && type == PS_TYPE_BOOLEAN)
        return &ps_system_boolean;

    // +/- R => R
    if ((operator == PS_OP_POS || operator == PS_OP_NEG) && type == PS_TYPE_REAL)
        return &ps_system_real;

    // +/NOT I/U => I/U
    if (operator == PS_OP_POS || operator == PS_OP_NOT)
    {
        if ((type == PS_TYPE_INTEGER || (type == PS_TYPE_SUBRANGE && base == PS_TYPE_INTEGER)) ||
            (type == PS_TYPE_UNSIGNED || (type == PS_TYPE_SUBRANGE && base == PS_TYPE_UNSIGNED)))
            return operand_type;
        else
            return NULL;
    }

    // - U => I
    if (operator == PS_OP_NEG && (type == PS_TYPE_UNSIGNED || (type == PS_TYPE_SUBRANGE && base == PS_TYPE_UNSIGNED)))
        return &ps_system_integer;

    // - I/R => I/R
    if (operator == PS_OP_NEG &&
        (type == PS_TYPE_INTEGER || type == PS_TYPE_REAL || (type == PS_TYPE_SUBRANGE && base == PS_TYPE_INTEGER)))
        return operand_type;

    return NULL;
}

ps_ast_unary_operation *ps_ast_create_unary_operation(uint16_t line, uint16_t column, ps_operator_unary operator,
                                                      ps_ast_node *operand)
{
    assert(operator == PS_OP_POS || operator == PS_OP_NEG || operator == PS_OP_NOT);
    assert(operand != NULL && ps_ast_node_check_group(operand, PS_AST_EXPRESSION));

    ps_ast_unary_operation *unary_operation = (ps_ast_unary_operation *)ps_ast_create_node(
            line, column, PS_AST_EXPRESSION, PS_AST_UNARY_OPERATION, sizeof(ps_ast_unary_operation));
    if (unary_operation == NULL)
        return NULL;
    unary_operation->operator = operator;
    unary_operation->operand = operand;
    unary_operation->result_type = ps_ast_unary_operation_get_result_type(operator, operand);

    return unary_operation;
}

ps_ast_node *ps_ast_free_unary_operation(ps_ast_unary_operation *unary_operation)
{
    assert(unary_operation != NULL);
    assert(unary_operation->kind == PS_AST_UNARY_OPERATION);

    unary_operation->operand = ps_ast_free_node(unary_operation->operand);
    ps_memory_free(PS_MEMORY_AST, unary_operation);

    return NULL;
}

// ==========================================================================================
// PS_AST_BINARY_OPERATION: +, -, *, /, DIV, MOD, AND, OR, XOR, SHL, SHR, =, <>, <, <=, >, >=
// ==========================================================================================

static bool ps_ast_binary_operation_is_comparison(ps_operator_binary operator)
{
    return operator == PS_OP_EQ || operator == PS_OP_GE || operator == PS_OP_GT || operator == PS_OP_LE ||
           operator == PS_OP_LT || operator == PS_OP_NE;
}

static ps_symbol *ps_ast_binary_operation_get_result_type_comparison(ps_operator_binary operator,
                                                                     ps_value_type left_base, ps_value_type right_base)
{
    bool ok = false;
    if (left_base == PS_TYPE_REAL || right_base == PS_TYPE_REAL)
        ok = true;
    else if (left_base == PS_TYPE_UNSIGNED && right_base == PS_TYPE_UNSIGNED)
        ok = true;
    else if (left_base == PS_TYPE_INTEGER && right_base == PS_TYPE_UNSIGNED)
        ok = true;
    else if (left_base == PS_TYPE_UNSIGNED && right_base == PS_TYPE_INTEGER)
        ok = true;
    else if (left_base == PS_TYPE_INTEGER && right_base == PS_TYPE_INTEGER)
        ok = true;
    else if (left_base == PS_TYPE_CHAR && right_base == PS_TYPE_CHAR)
        ok = true;
    else if (left_base == PS_TYPE_CHAR && right_base == PS_TYPE_STRING)
        ok = true;
    else if (left_base == PS_TYPE_STRING && right_base == PS_TYPE_CHAR)
        ok = true;
    else if (left_base == PS_TYPE_STRING && right_base == PS_TYPE_STRING)
        ok = true;
    else if (left_base == PS_TYPE_BOOLEAN && right_base == PS_TYPE_BOOLEAN)
        ok = operator == PS_OP_EQ || operator == PS_OP_NE;
    return ok ? &ps_system_boolean : NULL;
}

static ps_symbol *ps_ast_binary_operation_get_result_type_real_division(ps_value_type left_base,
                                                                        ps_value_type right_base)
{
    bool ok = false;
    if (left_base == PS_TYPE_REAL || right_base == PS_TYPE_REAL)
        ok = true;
    else if (left_base == PS_TYPE_REAL && right_base == PS_TYPE_UNSIGNED)
        ok = true;
    else if (left_base == PS_TYPE_REAL && right_base == PS_TYPE_INTEGER)
        ok = true;
    else if (left_base == PS_TYPE_UNSIGNED && right_base == PS_TYPE_REAL)
        ok = true;
    else if (left_base == PS_TYPE_INTEGER && right_base == PS_TYPE_REAL)
        ok = true;
    else if (left_base == PS_TYPE_UNSIGNED && right_base == PS_TYPE_UNSIGNED)
        ok = true;
    else if (left_base == PS_TYPE_INTEGER && right_base == PS_TYPE_UNSIGNED)
        ok = true;
    else if (left_base == PS_TYPE_UNSIGNED && right_base == PS_TYPE_INTEGER)
        ok = true;
    else if (left_base == PS_TYPE_INTEGER && right_base == PS_TYPE_INTEGER)
        ok = true;
    return ok ? &ps_system_real : NULL;
}

static bool ps_ast_binary_operation_is_string_concat(ps_operator_binary operator, ps_value_type left_base,
                                                     ps_value_type right_base)
{
    return ((operator == PS_OP_ADD) && (left_base == PS_TYPE_CHAR || left_base == PS_TYPE_STRING) &&
            (right_base == PS_TYPE_CHAR || right_base == PS_TYPE_STRING));
}

static bool ps_ast_binary_operation_is_boolean_operation(ps_operator_binary operator, ps_value_type left_base,
                                                         ps_value_type right_base)
{
    return (operator == PS_OP_AND || operator == PS_OP_OR || operator == PS_OP_XOR) && left_base == PS_TYPE_BOOLEAN &&
           right_base == PS_TYPE_BOOLEAN;
}

static bool ps_ast_binary_operation_is_real_operation(ps_operator_binary operator)
{
    return operator == PS_OP_ADD || operator == PS_OP_SUB || operator == PS_OP_MUL || operator == PS_OP_DIV_REAL;
}

static bool ps_ast_binary_operation_is_mixed_integer_unsigned(ps_value_type left_base, ps_value_type right_base)
{
    return (left_base == PS_TYPE_UNSIGNED && right_base == PS_TYPE_INTEGER) ||
           (left_base == PS_TYPE_INTEGER && right_base == PS_TYPE_UNSIGNED);
}

static ps_symbol *ps_ast_binary_operation_get_result_type_real_operation(ps_operator_binary operator,
                                                                         ps_value_type left_base,
                                                                         ps_value_type right_base)
{
    if (!ps_ast_binary_operation_is_real_operation(operator))
        return NULL;

    return left_base == PS_TYPE_REAL || right_base == PS_TYPE_REAL ? &ps_system_real : NULL;
}

static ps_symbol *ps_ast_binary_operation_get_result_type_shift_mod(ps_operator_binary operator,
                                                                    ps_value_type left_base, ps_value_type right_base)
{
    if (operator == PS_OP_SHL || operator == PS_OP_SHR)
    {
        if (left_base == PS_TYPE_UNSIGNED && right_base == PS_TYPE_INTEGER)
            return &ps_system_unsigned;
        if (left_base == PS_TYPE_INTEGER && right_base == PS_TYPE_UNSIGNED)
            return &ps_system_integer;
        return NULL;
    }

    if (operator == PS_OP_MOD && ps_ast_binary_operation_is_mixed_integer_unsigned(left_base, right_base))
        return left_base == PS_TYPE_UNSIGNED ? &ps_system_unsigned : &ps_system_integer;

    return NULL;
}

/**
 * Get result type of binary operation
 * @see doc/type-rules.md
 */
ps_symbol *ps_ast_binary_operation_get_result_type(ps_operator_binary operator, const ps_ast_node *left,
                                                   const ps_ast_node *right)
{
    const ps_symbol *left_type = ps_ast_node_get_type(left);
    const ps_symbol *right_type = ps_ast_node_get_type(right);

    if (left_type == NULL || right_type == NULL)
        return NULL;

    ps_value_type left_base = left_type->value->data.t->base;
    ps_value_type right_base = right_type->value->data.t->base;

    if (ps_ast_binary_operation_is_comparison(operator))
        return ps_ast_binary_operation_get_result_type_comparison(operator, left_base, right_base);

    if (operator == PS_OP_DIV_REAL)
        return ps_ast_binary_operation_get_result_type_real_division(left_base, right_base);

    if (ps_ast_binary_operation_is_string_concat(operator, left_base, right_base))
        return &ps_system_string;

    if (ps_ast_binary_operation_is_boolean_operation(operator, left_base, right_base))
        return &ps_system_boolean;

    ps_symbol *result_type = ps_ast_binary_operation_get_result_type_real_operation(operator, left_base, right_base);
    if (result_type != NULL)
        return result_type;

    result_type = ps_ast_binary_operation_get_result_type_shift_mod(operator, left_base, right_base);
    if (result_type != NULL)
        return result_type;

    if (left_base == PS_TYPE_UNSIGNED && right_base == PS_TYPE_UNSIGNED)
        return operator == PS_OP_SUB ? &ps_system_integer : &ps_system_unsigned;

    if (ps_ast_binary_operation_is_mixed_integer_unsigned(left_base, right_base))
        return left_base == PS_TYPE_UNSIGNED ? &ps_system_unsigned : &ps_system_integer;

    if (left_base == PS_TYPE_INTEGER && right_base == PS_TYPE_INTEGER)
        return &ps_system_integer;

    return NULL;
}

ps_ast_binary_operation *ps_ast_create_binary_operation(uint16_t line, uint16_t column, ps_operator_binary operator,
                                                        ps_ast_node *left, ps_ast_node *right)
{
    assert(
            // arithmetical
            operator == PS_OP_ADD || operator == PS_OP_SUB || operator == PS_OP_MUL || operator == PS_OP_DIV ||
            operator == PS_OP_DIV_REAL || operator == PS_OP_MOD ||
            // logical
            operator == PS_OP_AND || operator == PS_OP_OR || operator == PS_OP_XOR ||
            // bitwise
            operator == PS_OP_SHL || operator == PS_OP_SHR ||
            // comparison
            operator == PS_OP_EQ || operator == PS_OP_GE || operator == PS_OP_GT || operator == PS_OP_LE ||
            operator == PS_OP_LT || operator == PS_OP_NE);
    assert(left != NULL && left->group == PS_AST_EXPRESSION);
    assert(right != NULL && right->group == PS_AST_EXPRESSION);

    ps_ast_binary_operation *binary_operation = (ps_ast_binary_operation *)ps_ast_create_node(
            line, column, PS_AST_EXPRESSION, PS_AST_BINARY_OPERATION, sizeof(ps_ast_binary_operation));
    if (binary_operation == NULL)
        return NULL;
    binary_operation->operator = operator;
    binary_operation->left = left;
    binary_operation->right = right;
    binary_operation->result_type = ps_ast_binary_operation_get_result_type(operator, left, right);
    if (binary_operation->result_type == NULL)
    {
        ps_memory_free(PS_MEMORY_AST, binary_operation);
        return NULL;
    }

    return binary_operation;
}

ps_ast_node *ps_ast_free_binary_operation(ps_ast_binary_operation *binary_operation)
{
    assert(binary_operation != NULL);
    assert(binary_operation->kind == PS_AST_BINARY_OPERATION);

    binary_operation->left = ps_ast_free_node(binary_operation->left);
    binary_operation->right = ps_ast_free_node(binary_operation->right);
    ps_memory_free(PS_MEMORY_AST, binary_operation);

    return NULL;
}

// =============================================================================
// PS_AST_LITERAL_VALUE: integer, unsigned, real, string, boolean, char, enum
// =============================================================================

ps_ast_value *ps_ast_create_literal_value(uint16_t line, uint16_t column, ps_value literal)
{
    assert(literal.type != NULL);
    assert(literal.type == &ps_system_boolean || literal.type == &ps_system_char ||
           literal.type == &ps_system_integer || literal.type == &ps_system_real || literal.type == &ps_system_string ||
           literal.type == &ps_system_unsigned || literal.type->value->data.t->type == PS_TYPE_ENUM);

    ps_ast_value *literal_node = (ps_ast_value *)ps_ast_create_node(line, column, PS_AST_EXPRESSION,
                                                                    PS_AST_LITERAL_VALUE, sizeof(ps_ast_value));
    if (literal_node == NULL)
        return NULL;
    literal_node->value = literal;

    return literal_node;
}

ps_ast_node *ps_ast_free_value(ps_ast_value *value)
{
    assert(value != NULL);
    assert(value->kind == PS_AST_LITERAL_VALUE);

    ps_memory_free(PS_MEMORY_AST, value);

    return NULL;
}

// =============================================================================
// PS_AST_VARIABLE_SIMPLE
// =============================================================================

ps_ast_variable *ps_ast_create_variable_simple(uint16_t line, uint16_t column, ps_ast_block *owner,
                                               ps_ast_node_kind kind, ps_symbol *variable)
{
    assert(kind == PS_AST_RVALUE || kind == PS_AST_LVALUE);
    assert(variable == NULL || variable->kind == PS_SYMBOL_KIND_VARIABLE ||
           (kind == PS_AST_RVALUE && variable->kind == PS_SYMBOL_KIND_TYPE_DEFINITION));

    ps_ast_node_group group = kind == PS_AST_LVALUE ? PS_AST_GROUP_LVALUE : PS_AST_EXPRESSION;
    ps_ast_variable *variable_simple =
            (ps_ast_variable *)ps_ast_create_node(line, column, group, kind, sizeof(ps_ast_variable));
    if (variable_simple == NULL)
        return NULL;
    variable_simple->owner = owner;
    variable_simple->variable = variable;

    return variable_simple;
}

ps_ast_node *ps_ast_free_variable_simple(ps_ast_variable *variable_simple)
{
    assert(variable_simple != NULL);
    assert(variable_simple->kind == PS_AST_RVALUE || variable_simple->kind == PS_AST_LVALUE);

    ps_memory_free(PS_MEMORY_AST, variable_simple);

    return NULL;
}

// =============================================================================
// PS_AST_VARIABLE_ARRAY
// =============================================================================

ps_ast_variable *ps_ast_create_variable_array(uint16_t line, uint16_t column, ps_ast_block *owner,
                                              ps_ast_node_kind kind, ps_symbol *variable, int dimensions,
                                              ps_ast_node **indexes)
{
    assert(kind == PS_AST_RVALUE || kind == PS_AST_LVALUE);
    assert(variable != NULL);
    assert(dimensions >= 1);
    assert(indexes != NULL);

    ps_ast_node_group group = kind == PS_AST_RVALUE ? PS_AST_EXPRESSION : PS_AST_GROUP_LVALUE;
    // struct + VLA for indexes
    size_t size = sizeof(ps_ast_variable) + dimensions * sizeof(ps_ast_node *);
    ps_ast_variable *variable_array = (ps_ast_variable *)ps_ast_create_node(line, column, group, kind, size);
    if (variable_array == NULL)
        return NULL;
    variable_array->owner = owner;
    variable_array->variable = variable;
    variable_array->dimensions = dimensions;
    for (int i = 0; i < variable_array->dimensions; i++)
    {
        variable_array->indexes[i] = indexes[i];
    }

    return variable_array;
}

ps_ast_node *ps_ast_free_variable_array(ps_ast_variable *variable)
{
    assert(variable != NULL);
    assert(variable->kind == PS_AST_LVALUE || variable->kind == PS_AST_RVALUE);

    for (int i = 0; i < variable->dimensions; i++)
    {
        ps_ast_free_node(variable->indexes[i]);
        variable->indexes[i] = NULL;
    }
    // ps_memory_free(PS_MEMORY_AST, variable->indexes);
    ps_memory_free(PS_MEMORY_AST, variable);

    return NULL;
}

// =============================================================================
// PS_AST_VARIABLE
// =============================================================================

ps_ast_node *ps_ast_free_variable(ps_ast_variable *variable)
{
    assert(variable != NULL);
    assert(variable->kind == PS_AST_LVALUE || variable->kind == PS_AST_RVALUE);

    if (variable->dimensions == 0)
        ps_ast_free_variable_simple(variable);
    else
        ps_ast_free_variable_array(variable);

    return NULL;
}
