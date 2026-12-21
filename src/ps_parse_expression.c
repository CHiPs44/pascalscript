/*
    This file is part of the PascalScript Pascal compiler.
    SPDX-FileCopyrightText: 2025 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <errno.h>
#include <string.h>

#include "ps_array.h"
#include "ps_ast.h"
#include "ps_ast_debug.h"
#include "ps_compiler.h"
#include "ps_executable.h"
#include "ps_functions.h"
#include "ps_parse.h"
#include "ps_parse_call.h"
#include "ps_parse_executable.h"
#include "ps_parse_expression.h"
#include "ps_parser.h"
#include "ps_procedures.h"
#include "ps_string.h"
#include "ps_system.h"
#include "ps_type_definition.h"

// clang-format off

static bool ps_parse_or_expression        (ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression);
static bool ps_parse_and_expression       (ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression);
static bool ps_parse_relational_expression(ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression);
static bool ps_parse_simple_expression    (ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression);
static bool ps_parse_term                 (ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression);
static bool ps_parse_factor               (ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression);
static bool ps_parse_function_call        (ps_compiler *compiler, ps_ast_block *block, ps_ast_call **call, ps_symbol *function);

// clang-format on

/**
 *  This is the entry point for parsing all expressions.
 */
bool ps_parse_expression(ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression)
{
    return ps_parse_or_expression(compiler, block, expression);
}

/**
 * Parse
 *      or_expression = and_expression { ( 'OR' | 'XOR' ) and_expression }
 * Goal:
 *      make A < 1 OR A > 10 OR A = 5 OR ... work without parenthesis
 *      ByteValue OR $0F should work too
 * AST:
 *      A               => A
 *      A or B          => binary_op(or, A, B)
 *      A or B xor C    => binary_op(xor, binary_op(or, A, B), C)
 */
static bool ps_parse_or_expression(ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression)
{
    PARSE_BEGIN("OR_EXPRESSION", "");

    static ps_token_type or_operators[] = {PS_TOKEN_OR, PS_TOKEN_XOR};
    static size_t or_operator_count = sizeof(or_operators) / sizeof(ps_token_type);
    ps_ast_node *left = NULL;
    ps_ast_node *right = NULL;
    ps_token_type or_operator = PS_TOKEN_NONE;

    if (!ps_parse_and_expression(compiler, block, &left))
        TRACE_ERROR("AND1");
    do
    {
        or_operator = ps_parser_expect_token_types(compiler->parser, or_operator_count, or_operators);
        if (or_operator == PS_TOKEN_NONE)
        {
            break;
        }
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        if (!ps_parse_and_expression(compiler, block, &right))
            TRACE_ERROR("AND2");
        ps_operator_binary operator = ps_operator_binary_from_token(or_operator);
        if (operator == PS_OP_BINARY_INVALID)
            return ps_compiler_set_error_message(compiler, PS_ERROR_UNEXPECTED_TOKEN,
                                                 "Token %s (%d) has no matching AST binary operator",
                                                 ps_token_get_keyword(or_operator), or_operator);
        left = (ps_ast_node *)ps_ast_create_binary_operation(start_line, start_column, operator, left, right);
        if (left == NULL)
            TRACE_ERROR("BINARY_OP (OR)")
    } while (true);

    *expression = left;

    PARSE_END("OR");
}

/**
 * Parse and expression:
 *      relational_expression { 'AND' relational_expression }
 * Goal:
 *      make A < 1 AND A > 10 AND B = 5 AND ... work without parenthesis
 *      ByteValue AND $0F should work too
 * AST:
 *      A               => A
 *      A and B         => binary_op(and, A, B)
 *      A and B and C   => binary_op(and, binary(and, A, B), C)
 */
static bool ps_parse_and_expression(ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression)
{
    PARSE_BEGIN("AND_EXPRESSION", "");

    static ps_token_type and_operators[] = {PS_TOKEN_AND};
    static size_t and_operator_count = sizeof(and_operators) / sizeof(ps_token_type);
    ps_ast_node *left = NULL;
    ps_ast_node *right = NULL;
    ps_token_type and_operator = PS_TOKEN_NONE;

    if (!ps_parse_relational_expression(compiler, block, &left))
        TRACE_ERROR("RELATIONAL1");
    do
    {
        and_operator = ps_parser_expect_token_types(compiler->parser, and_operator_count, and_operators);
        if (and_operator == PS_TOKEN_NONE)
        {
            break;
        }
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        if (!ps_parse_relational_expression(compiler, block, &right))
            TRACE_ERROR("RELATIONAL2");
        ps_operator_binary operator = ps_operator_binary_from_token(and_operator);
        if (operator == PS_OP_BINARY_INVALID)
        {
            ps_compiler_set_message(compiler, "Token %s (%d) has no matching AST binary operator",
                                    ps_token_get_keyword(and_operator), and_operator);
            RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
        }
        left = (ps_ast_node *)ps_ast_create_binary_operation(start_line, start_column, operator, left, right);
        if (left == NULL)
            TRACE_ERROR("BINARY_OP (AND)");
    } while (true);

    *expression = left;

    PARSE_END("AND");
}

/**
 * Parse relational expression:
 *      simple_expression '<' | '<=' | '>' | '>=' | '=' | '<>' simple_expression
 * AST:
 *      A           => A
 *      A >= B      => binary_op(GE, A, B)
 */
static bool ps_parse_relational_expression(ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression)
{
    PARSE_BEGIN("RELATIONAL_EXPRESSION", "");

    static ps_token_type relational_operators[] = {
            // <         <=           >            >=           =            <>
            PS_TOKEN_LT, PS_TOKEN_LE, PS_TOKEN_GT, PS_TOKEN_GE, PS_TOKEN_EQ, PS_TOKEN_NE,
    };
    ps_ast_node *left = NULL;
    ps_ast_node *right = NULL;
    ps_token_type relational_operator = PS_TOKEN_NONE;

    if (!ps_parse_simple_expression(compiler, block, &left))
        TRACE_ERROR("RELATIONAL1");
    // No loop, only one relational operator allowed, no a <= b <= c
    relational_operator = ps_parser_expect_token_types(
            compiler->parser, sizeof(relational_operators) / sizeof(ps_token_type), relational_operators);
    if (relational_operator == PS_TOKEN_NONE)
    {
        *expression = left;
    }
    else
    {
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        if (!ps_parse_simple_expression(compiler, block, &right))
            TRACE_ERROR("RELATIONAL2");
        ps_operator_binary operator = ps_operator_binary_from_token(relational_operator);
        if (operator == PS_OP_BINARY_INVALID)
        {
            ps_compiler_set_message(compiler, "Token %s (%d) has no matching AST binary operator",
                                    ps_token_get_keyword(relational_operator), relational_operator);
            RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
        }
        *expression = (ps_ast_node *)ps_ast_create_binary_operation(start_line, start_column, operator, left, right);
    }
    PARSE_END("RELATIONAL");
}

/**
 * Parse simple expression:
 *      term [ '+' | '-' term ]*
 * NB: 'OR' | 'XOR' are accounted by or_expression
 * AST:
 *      A           => A
 *      A + B       => binary(+, A, B)
 *      A + B + C   => binary(+, binary(+, A, B), C)
 */
static bool ps_parse_simple_expression(ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression)
{
    PARSE_BEGIN("SIMPLE_EXPRESSION", "");

    static ps_token_type additive_operators[] = {PS_TOKEN_PLUS, PS_TOKEN_MINUS};
    size_t additive_operator_count = sizeof(additive_operators) / sizeof(ps_token_type);
    ps_ast_node *left = NULL;
    ps_ast_node *right = NULL;
    ps_token_type additive_operator = PS_TOKEN_NONE;

    if (!ps_parse_term(compiler, block, &left))
        TRACE_ERROR("TERM");
    do
    {
        additive_operator = ps_parser_expect_token_types(compiler->parser, additive_operator_count, additive_operators);
        if (additive_operator == PS_TOKEN_NONE)
        {
            *expression = left;
            break;
        }
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        if (!ps_parse_term(compiler, block, &right))
            TRACE_ERROR("TERM");
        ps_operator_binary operator = ps_operator_binary_from_token(additive_operator);
        if (operator == PS_OP_BINARY_INVALID)
        {
            ps_compiler_set_message(compiler, "Token %s (%d) has no matching AST binary operator",
                                    ps_token_get_keyword(additive_operator), additive_operator);
            RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
        }
        left = (ps_ast_node *)ps_ast_create_binary_operation(start_line, start_column, operator, left, right);
        if (left == NULL)
            TRACE_ERROR("BINARY_OP (SIMPLE)");
    } while (true);

    PARSE_END("SIMPLE");
}

/**
 * Parse term:
 *      factor [ '*' | '/' | 'DIV' | 'MOD' | 'AND' | 'SHL' | 'SHR' | 'AS' factor ]*
 */
static bool ps_parse_term(ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression)
{
    PARSE_BEGIN("TERM", "");

    static ps_token_type multiplicative_operators[] = {PS_TOKEN_STAR, PS_TOKEN_SLASH, PS_TOKEN_DIV,
                                                       PS_TOKEN_MOD,  PS_TOKEN_SHL,   PS_TOKEN_SHR};
    size_t multiplicative_operator_count = sizeof(multiplicative_operators) / sizeof(ps_token_type);
    ps_ast_node *left = NULL;
    ps_ast_node *right = NULL;
    ps_token_type multiplicative_operator = PS_TOKEN_NONE;

    if (!ps_parse_factor(compiler, block, &left))
        TRACE_ERROR("FACTOR");
    do
    {
        multiplicative_operator =
                ps_parser_expect_token_types(compiler->parser, multiplicative_operator_count, multiplicative_operators);
        if (multiplicative_operator == PS_TOKEN_NONE)
        {
            *expression = left;
            break;
        }
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        if (!ps_parse_factor(compiler, block, &right))
            TRACE_ERROR("FACTOR");
        ps_operator_binary operator = ps_operator_binary_from_token(multiplicative_operator);
        if (operator == PS_OP_BINARY_INVALID)
        {
            ps_compiler_set_message(compiler, "Token %s (%d) has no matching AST binary operator",
                                    ps_token_get_keyword(multiplicative_operator), multiplicative_operator);
            RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
        }
        left = (ps_ast_node *)ps_ast_create_binary_operation(start_line, start_column, operator, left, right);
        if (left == NULL)
            TRACE_ERROR("BINARY_OP (term)");
    } while (true);

    PARSE_END("TERM");
}

static bool ps_parse_factor_identifier_array(ps_compiler *compiler, ps_ast_block *block, ps_symbol *symbol,
                                             ps_ast_node **factor)
{
    PARSE_BEGIN("FACTOR", "ARRAY");

    // Re-check that the symbol is an array
    const ps_type_definition *type_def = ps_array_get_type_def(symbol->value->type);
    if (type_def == NULL)
        RETURN_ERROR(PS_ERROR_EXPECTED_ARRAY)
    READ_NEXT_TOKEN_OR_RETURN_FALSE
    int dimensions = ps_array_get_dimensions(symbol);

    // '['
    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_LEFT_BRACKET)
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    // [ expression [ ',' expression ]* ]
    ps_ast_node *indexes[PS_ARRAY_MAX_DIMENSIONS] = {0};
    ps_ast_node *index = NULL;
    int i = 0;
    do
    {
        if (!ps_parse_expression(compiler, block, &index))
        {
            ps_compiler_set_message(compiler, "Index %d is invalid", i);
            TRACE_ERROR("INDEX")
        }
        indexes[i] = index;
        if (lexer->current_token.type == PS_TOKEN_COMMA)
        {
            i++;
            if (i >= dimensions)
                RETURN_ERROR(PS_ERROR_TOO_MANY_DIMENSIONS)
            READ_NEXT_TOKEN_OR_RETURN_FALSE
        }
        else
            break;
    } while (true);

    if (i != dimensions - 1)
        RETURN_ERROR(PS_ERROR_NOT_ENOUGH_DIMENSIONS)

    // ']'
    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_RIGHT_BRACKET)
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    // Create the variable array AST node
    ps_ast_variable *ast_variable =
            ps_ast_create_variable_array(start_line, start_column, block, PS_AST_RVALUE, symbol, dimensions, indexes);
    if (ast_variable == NULL)
        TRACE_ERROR("VARIABLE_ARRAY")
    *factor = (ps_ast_node *)ast_variable;

    PARSE_END("OK")
}

/**
 * @brief Parse constant, variable reference or function call
 * @details
 * Actual:
 *  constant reference = identifier
 *  variable reference = identifier
 *  function call      = identifier [ '(' [ expression [ ',' expression ]* ]')' ]
 * Next steps:
 *  enum     reference = identifier
 *  vector access
 *      variable reference = identifier [ '[' expression ']' ]
 *  multi-dimensional arrays instead of vectors
 *      variable reference = identifier [ '[' expression [ ',' expression ]* ']' ]
 */
static bool ps_parse_factor_identifier(ps_compiler *compiler, ps_ast_block *block, ps_ast_node **factor)
{
    PARSE_BEGIN("FACTOR", "IDENTIFIER");

    ps_identifier identifier;
    ps_ast_block *owner = NULL;
    ps_symbol *symbol = NULL;
    ps_value value = {0};
    ps_ast_call *call = NULL;

    COPY_IDENTIFIER(identifier)
    if (!ps_compiler_find_symbol(compiler, block, identifier, false, &owner, &symbol))
        RETURN_ERROR(PS_ERROR_SYMBOL_NOT_FOUND);

    switch (symbol->kind)
    {
    case PS_SYMBOL_KIND_CONSTANT:
    case PS_SYMBOL_KIND_VARIABLE:
        if (compiler->debug >= PS_DEBUG_VERBOSE)
        {
            fprintf(stderr, "INFO\tFACTOR: identifier '%s' is a '%s' of type '%s'\n", symbol->name,
                    ps_symbol_get_kind_name(symbol->kind),
                    ps_type_definition_get_name(symbol->value->type->value->data.t));
        }
        if (ps_value_is_array(symbol->value))
        {
            if (!ps_parse_factor_identifier_array(compiler, block, symbol, factor))
                TRACE_ERROR("ARRAY")
        }
        else
        {
            if (symbol->kind == PS_SYMBOL_KIND_VARIABLE)
                *factor = (ps_ast_node *)ps_ast_create_variable_simple(start_line, start_column, owner, PS_AST_RVALUE,
                                                                       symbol);
            else
            {
                value.allocated = false;
                value.type = symbol->value->type;
                value.data = symbol->value->data;
                *factor = (ps_ast_node *)ps_ast_create_literal_value(start_line, start_column, value);
            }
            if (*factor == NULL)
                RETURN_ERROR(PS_ERROR_OUT_OF_MEMORY)
            READ_NEXT_TOKEN_OR_RETURN_FALSE
        }
        break;
    case PS_SYMBOL_KIND_FUNCTION:
        if (!ps_parse_function_call(compiler, block, &call, symbol))
            TRACE_ERROR("FUNCTION")
        *factor = (ps_ast_node *)(call);
        break;
    default:
        RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
    }

    PARSE_END("OK")
}

/**
 * @brief Parse factor
 * @details
 *  factor  = '(' , expression , ')'
 *          | [ '+' | '-' | 'NOT' ] factor
 *          | string_value | char_value | integer_value | unsigned_value | real_value | boolean_value
 *          | constant_reference
 *          | variable_reference
 *          | function_call
 * Next steps:
 *          | enum_value
 *          | nil
 */
static bool ps_parse_factor(ps_compiler *compiler, ps_ast_block *block, ps_ast_node **expression)
{
    PARSE_BEGIN("FACTOR", "");

    ps_value factor_value = {.type = &ps_system_none, .data = {0}};

    switch (lexer->current_token.type)
    {
    // *** Parenthesized expression ***
    case PS_TOKEN_LEFT_PARENTHESIS:
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        if (!ps_parse_expression(compiler, block, expression))
            TRACE_ERROR("EXPRESSION");
        EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_RIGHT_PARENTHESIS)
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        break;
    // *** Unary operators ***
    case PS_TOKEN_PLUS:
    case PS_TOKEN_MINUS:
    case PS_TOKEN_NOT:
        ps_operator_unary operator_unary = ps_operator_unary_from_token(lexer->current_token.type);
        if (operator_unary == PS_OP_UNARY_INVALID)
            RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        ps_ast_node *operand = NULL;
        if (!ps_parse_factor(compiler, block, &operand))
            TRACE_ERROR("UNARY");
        *expression = (ps_ast_node *)ps_ast_create_unary_operation(start_line, start_column, operator_unary, operand);
        if (*expression == NULL)
            RETURN_ERROR(PS_ERROR_OUT_OF_MEMORY)
        PARSE_END("OK UNARY")
    // *** Identifier: variable, constant, enumeration value, function ***
    case PS_TOKEN_IDENTIFIER:
        if (!ps_parse_factor_identifier(compiler, block, expression))
            TRACE_ERROR("IDENTIFIER")
        break;
    // ***Literal values ***
    case PS_TOKEN_CHAR_VALUE:
        factor_value.type = &ps_system_char;
        factor_value.data.c = lexer->current_token.value.c;
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        break;
    case PS_TOKEN_INTEGER_VALUE:
        factor_value.type = &ps_system_integer;
        factor_value.data.i = lexer->current_token.value.i;
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        break;
    case PS_TOKEN_UNSIGNED_VALUE:
        factor_value.type = &ps_system_unsigned;
        factor_value.data.u = lexer->current_token.value.u;
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        break;
    case PS_TOKEN_REAL_VALUE:
        factor_value.type = &ps_system_real;
        factor_value.data.r = lexer->current_token.value.r;
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        break;
    case PS_TOKEN_BOOLEAN_VALUE:
        factor_value.type = &ps_system_boolean;
        factor_value.data.b = lexer->current_token.value.b;
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        break;
    case PS_TOKEN_STRING_VALUE:
        factor_value.type = &ps_system_string;
        factor_value.data.s = ps_string_heap_create(compiler->string_heap, (char *)lexer->current_token.value.s->str);
        if (factor_value.data.s == NULL)
        {
            ps_compiler_set_error_message(compiler, ps_error_map_errno(), "Failed to create string value: %s",
                                          strerror(errno));
            TRACE_ERROR("STRING_VALUE")
        }
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        break;
    case PS_TOKEN_NIL:
        compiler->error = PS_ERROR_NOT_IMPLEMENTED;
        TRACE_ERROR("NIL");
    default:
        RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
    }

    if (factor_value.type != &ps_system_none)
    {
        ps_ast_value *literal_value = ps_ast_create_literal_value(start_line, start_column, factor_value);
        if (literal_value == NULL)
            RETURN_ERROR(PS_ERROR_OUT_OF_MEMORY)
        *expression = (ps_ast_node *)literal_value;
    }

    PARSE_END("OK")
}

static bool ps_parse_function_call_random(ps_compiler *compiler, ps_ast_block *block, int *n_args, ps_ast_node **arg)
{
    PARSE_BEGIN("FUNCTION_CALL", "RANDOM");
    (void)start_line;
    (void)start_column;

    // Random function can be called with 3 signatures:
    //  1. Random or Random() => Real from 0.0 (included) to 1.0 (excluded)
    //  2. Random(Integer)    => Integer
    //  3. Random(Unsigned)   => Unsigned
    if (lexer->current_token.type == PS_TOKEN_LEFT_PARENTHESIS)
    {
        // Skip '(' and ')' or get parameter enclosed in parentheses
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        if (lexer->current_token.type == PS_TOKEN_RIGHT_PARENTHESIS)
        {
            *n_args = 0;
            *arg = NULL;
            READ_NEXT_TOKEN_OR_RETURN_FALSE
        }
        else
        {
            *n_args = 1;
            if (!ps_parse_expression(compiler, block, arg))
                TRACE_ERROR("PARAMETER");
            EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_RIGHT_PARENTHESIS)
            READ_NEXT_TOKEN_OR_RETURN_FALSE
        }
    }
    else
    {
        *n_args = 0;
        *arg = NULL;
    }

    PARSE_END("OK")
}

static bool ps_parse_function_call_low_high(ps_compiler *compiler, ps_ast_block *block, ps_symbol **symbol)
{
    PARSE_BEGIN("FUNCTION_CALL", "LOW_HIGH")
    (void)start_line;
    (void)start_column;

    ps_ast_block *owner = NULL;
    ps_identifier identifier = {0};

    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_LEFT_PARENTHESIS)
    READ_NEXT_TOKEN_OR_RETURN_FALSE
    // Integer, Unsigned, Char or Identifier (type definition or variable)
    if (lexer->current_token.type != PS_TOKEN_IDENTIFIER && lexer->current_token.type != PS_TOKEN_INTEGER &&
        lexer->current_token.type != PS_TOKEN_UNSIGNED && lexer->current_token.type != PS_TOKEN_CHAR)
        RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
    COPY_IDENTIFIER(identifier)
    if (!ps_compiler_find_symbol(compiler, block, identifier, false, &owner, symbol))
        RETURN_ERROR(PS_ERROR_SYMBOL_NOT_FOUND)
    // Check that the symbol is a type definition or a variable of an ordinal type
    bool supported_type = false;
    if ((*symbol)->kind == PS_SYMBOL_KIND_TYPE_DEFINITION)
    {
        const ps_type_definition *type_def = ps_symbol_get_type_def(*symbol);
        supported_type = ps_type_definition_is_ordinal(type_def) || ps_type_definition_is_array(type_def);
    }
    else
    {
        const ps_value *value = (*symbol)->value;
        supported_type = ps_value_is_ordinal(value) || ps_value_is_array(value);
    }
    if (!supported_type)
    {
        ps_compiler_set_message(compiler, "Low/High: expected ordinal or array type for argument %s", (*symbol)->name);
        RETURN_ERROR(PS_ERROR_UNEXPECTED_TYPE)
    }
    // Check next token is ')' and skip it
    READ_NEXT_TOKEN_OR_RETURN_FALSE
    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_RIGHT_PARENTHESIS)
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    PARSE_END("OK")
}

static bool ps_parse_function_call_func2argv(ps_compiler *compiler, ps_symbol *function, ps_ast_block *block,
                                             ps_ast_node **arg1, ps_ast_node **arg2)
{
    PARSE_BEGIN("FUNCTION_CALL", "FUNC2ARGV");
    (void)start_line;
    (void)start_column;

    // '('
    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_LEFT_PARENTHESIS)
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    // Parse first argument
    if (!ps_parse_expression(compiler, block, arg1))
        TRACE_ERROR("ARG1")
    ps_symbol *type1 = ps_ast_node_get_type(*arg1);
    ps_value value1 = {.allocated = false, .type = type1, .data = {0}};
    if (function == &ps_system_function_logn || function == &ps_system_function_power)
    {
        if (type1 == NULL || (!ps_value_is_number(&value1) && !ps_value_is_real(&value1)))
        {
            ps_compiler_set_message(compiler, "%s: expected number for argument #1, got %s", function->name,
                                    type1 == NULL ? "NULL!" : ps_value_get_type_name(&value1));
            RETURN_ERROR(PS_ERROR_EXPECTED_NUMBER)
        }
    }
    else if (function == &ps_system_function_pos)
    {
        if (type1 == NULL || (!ps_value_is_char(&value1) && !ps_value_is_string(&value1)))
        {
            ps_compiler_set_message(compiler, "%s: expected number for argument #1, got %s", function->name,
                                    type1 == NULL ? "NULL!" : ps_value_get_type_name(&value1));
            RETURN_ERROR(PS_ERROR_EXPECTED_CHAR_OR_STRING)
        }
    }

    // ','
    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_COMMA)
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    // Parse second argument
    if (!ps_parse_expression(compiler, block, arg2))
        TRACE_ERROR("ARG2")
    ps_symbol *type2 = ps_ast_node_get_type(*arg2);
    ps_value value2 = {.allocated = false, .type = type2, .data = {0}};
    if (function == &ps_system_function_logn || function == &ps_system_function_power)
    {
        if (type1 == NULL || (!ps_value_is_number(&value2) && !ps_value_is_real(&value2)))
        {
            ps_compiler_set_message(compiler, "%s: expected number for argument #1, got %s", function->name,
                                    type1 == NULL ? "NULL!" : ps_value_get_type_name(&value2));
            RETURN_ERROR(PS_ERROR_EXPECTED_NUMBER)
        }
    }
    else if (function == &ps_system_function_pos)
    {
        if (type1 == NULL || (!ps_value_is_char(&value1) && !ps_value_is_string(&value2)))
        {
            ps_compiler_set_message(compiler, "%s: expected number for argument #1, got %s", function->name,
                                    type1 == NULL ? "NULL!" : ps_value_get_type_name(&value2));
            RETURN_ERROR(PS_ERROR_EXPECTED_CHAR_OR_STRING)
        }
    }

    // ')'
    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_RIGHT_PARENTHESIS)
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    PARSE_END("OK")
}

static bool ps_parse_function_call_copy(ps_compiler *compiler, ps_ast_block *block, ps_ast_node **arg1,
                                        ps_ast_node **arg2, ps_ast_node **arg3)
{
    PARSE_BEGIN("FUNCTION_CALL", "COPY");
    (void)start_line;
    (void)start_column;

    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_LEFT_PARENTHESIS)
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    if (!ps_parse_expression(compiler, block, arg1))
        TRACE_ERROR("ARG1")
    ps_symbol *type1 = ps_ast_node_get_type(*arg1);
    ps_value value1 = {.allocated = false, .type = type1, .data = {0}};
    if (type1 == NULL || !ps_value_is_string(&value1))
    {
        ps_compiler_set_message(compiler, "%s: expected String for argument #1, got %s", "COPY",
                                type1 == NULL ? "NULL!" : ps_value_get_type_name(&value1));
        RETURN_ERROR(PS_ERROR_EXPECTED_STRING)
    }

    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_COMMA)
    READ_NEXT_TOKEN_OR_RETURN_FALSE
    if (!ps_parse_expression(compiler, block, arg2))
        TRACE_ERROR("ARG2")
    ps_symbol *type2 = ps_ast_node_get_type(*arg2);
    ps_value value2 = {.allocated = false, .type = type2, .data = {0}};
    if (type2 == NULL || (!ps_value_is_integer(&value2) && !ps_value_is_unsigned(&value2)))
    {
        ps_compiler_set_message(compiler, "COPY: expected Integer or Unsigned for argument #2, got %s",
                                type2 == NULL ? "NULL!" : ps_value_get_type_name(&value2));
        RETURN_ERROR(PS_ERROR_EXPECTED_INTEGER)
    }

    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_COMMA)
    READ_NEXT_TOKEN_OR_RETURN_FALSE
    if (!ps_parse_expression(compiler, block, arg3))
        TRACE_ERROR("ARG3")
    ps_symbol *type3 = ps_ast_node_get_type(*arg3);
    ps_value value3 = {.allocated = false, .type = type3, .data = {0}};
    if (type3 == NULL || (!ps_value_is_integer(&value3) && !ps_value_is_unsigned(&value3)))
    {
        ps_compiler_set_message(compiler, "COPY: expected Integer or Unsigned for argument #3, got %s",
                                type3 == NULL ? "NULL!" : ps_value_get_type_name(&value3));
        RETURN_ERROR(PS_ERROR_EXPECTED_INTEGER)
    }

    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_RIGHT_PARENTHESIS)
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    PARSE_END("OK")
}

static bool ps_parse_function_call_concat(ps_compiler *compiler, ps_ast_block *block, int *n_args,
                                          ps_ast_node *args[PS_PARAMETERS_MAX])
{
    PARSE_BEGIN("FUNCTION_CALL", "CONCAT");
    (void)start_line;
    (void)start_column;

    EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_LEFT_PARENTHESIS)
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    if (lexer->current_token.type == PS_TOKEN_RIGHT_PARENTHESIS)
    {
        ps_compiler_set_message(compiler, "Concat expects at least 1 argument");
        RETURN_ERROR(PS_ERROR_PARAMETER_COUNT_MISMATCH)
    }

    while (true)
    {
        if (*n_args >= PS_PARAMETERS_MAX)
        {
            ps_compiler_set_message(compiler, "Concat expects at most %u arguments", PS_PARAMETERS_MAX);
            GOTO_CLEANUP(PS_ERROR_TOO_MANY_ARGUMENTS)
        }

        if (!ps_parse_expression(compiler, block, &args[*n_args]))
            goto cleanup;
        (*n_args)++;
        ps_symbol *type = ps_ast_node_get_type(args[*n_args - 1]);
        ps_value value = {.allocated = false, .type = type, .data = {0}};
        if (type == NULL || (!ps_value_is_char(&value) && !ps_value_is_string(&value)))
        {
            ps_compiler_set_message(compiler, "Concat: expected Char or String for argument #%d, got %s", *n_args,
                                    type == NULL ? "NULL!" : ps_value_get_type_name(&value));
            GOTO_CLEANUP(PS_ERROR_EXPECTED_CHAR_OR_STRING)
        }
        if (lexer->current_token.type == PS_TOKEN_RIGHT_PARENTHESIS)
        {
            READ_NEXT_TOKEN_OR_GOTO_CLEANUP
            break;
        }
        if (lexer->current_token.type != PS_TOKEN_COMMA)
        {
            ps_compiler_set_message(compiler, "Concat: expected ',' or ')' after argument #%d", *n_args);
            GOTO_CLEANUP(PS_ERROR_INVALID_PARAMETERS)
        }
        READ_NEXT_TOKEN_OR_GOTO_CLEANUP
    }

    PARSE_END("OK")

cleanup:
    for (int i = 0; i < *n_args; i++)
        args[i] = ps_ast_free_node(args[i]);
    return false;
}

/**
 * Parse system function call:
 *      identifier [ '(' , expression | variable_reference [ ',' , expression | variable_reference ]* ')' ]
 */
static bool ps_parse_function_call_system(ps_compiler *compiler, ps_ast_block *block, ps_ast_call **call,
                                          ps_symbol *function)
{
    PARSE_BEGIN("FUNCTION_CALL", "SYSTEM");

    int n_args = 0;
    ps_ast_node *args[PS_PARAMETERS_MAX] = {0};
    ps_symbol *symbol = NULL;
    ps_ast_variable *symbol_node = NULL;
    ps_ast_node *arg1 = NULL;
    ps_ast_node *arg2 = NULL;

    READ_NEXT_TOKEN_OR_RETURN_FALSE

    if (function == &ps_system_function_random)
    {
        if (!ps_parse_function_call_random(compiler, block, &n_args, &args[0]))
            TRACE_ERROR("RANDOM")
    }
    else if (function == &ps_system_function_get_tick_count)
    {
        // No arguments, skip optional '(' and ')'
        if (lexer->current_token.type == PS_TOKEN_LEFT_PARENTHESIS)
        {
            READ_NEXT_TOKEN_OR_RETURN_FALSE
            EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_RIGHT_PARENTHESIS)
            READ_NEXT_TOKEN_OR_RETURN_FALSE
        }
        n_args = 0;
    }
    else if (function == &ps_system_function_low || function == &ps_system_function_high)
    {
        // Low and High have one "symbolic" argument
        if (!ps_parse_function_call_low_high(compiler, block, &symbol))
            TRACE_ERROR("LOW_HIGH")
        symbol_node = ps_ast_create_variable_simple(start_line, start_column, block, PS_AST_RVALUE, symbol);
        n_args = 1;
        args[0] = (ps_ast_node *)symbol_node;
    }
    else if (function == &ps_system_function_power || function == &ps_system_function_logn ||
             function == &ps_system_function_pos)
    {
        // LogN, Power and Pos functions have two "by value" arguments
        if (!ps_parse_function_call_func2argv(compiler, function, block, &arg1, &arg2))
            TRACE_ERROR("POWER")
        n_args = 2;
        args[0] = arg1;
        args[1] = arg2;
    }
    else if (function == &ps_system_function_copy)
    {
        ps_ast_node *arg3 = NULL;
        if (!ps_parse_function_call_copy(compiler, block, &arg1, &arg2, &arg3))
            TRACE_ERROR("COPY")
        n_args = 3;
        args[0] = arg1;
        args[1] = arg2;
        args[2] = arg3;
    }
    else if (function == &ps_system_function_concat)
    {
        if (!ps_parse_function_call_concat(compiler, block, &n_args, args))
            TRACE_ERROR("CONCAT")
    }
    else
    {
        // all other functions have one "by value" argument for now
        // examples: Ord, Chr, Pred, Succ, Sin, Cos, ...
        EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_LEFT_PARENTHESIS)
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        if (!ps_parse_expression(compiler, block, &arg1))
            TRACE_ERROR("ARG");
        ps_ast_debug_node(0, arg1);
        EXPECT_TOKEN_OR_RETURN_FALSE(PS_TOKEN_RIGHT_PARENTHESIS)
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        n_args = 1;
        args[0] = arg1;
    }

    if (n_args < 0 || n_args > PS_PARAMETERS_MAX)
    {
        ps_compiler_set_message(compiler, "System functions must have at most %u arguments", PS_PARAMETERS_MAX);
        RETURN_ERROR(PS_ERROR_INVALID_PARAMETERS)
    }

    *call = ps_ast_create_call(start_line, start_column, PS_AST_FUNCTION_CALL, function, (uint16_t)n_args,
                               n_args == 0 ? NULL : args, NULL);

    PARSE_END("OK")
}

/**
 * Parse system or user function call:
 *      identifier [ '(' [ expression | variable_reference [ ',' expression | variable_reference ]* ] ')' ]
 */
static bool ps_parse_function_call(ps_compiler *compiler, ps_ast_block *block, ps_ast_call **call, ps_symbol *function)
{
    PARSE_BEGIN("FUNCTION_CALL", "");
    (void)start_line;
    (void)start_column;

    if (function->system)
    {
        if (!ps_parse_function_call_system(compiler, block, call, function))
            TRACE_ERROR("SYSTEM")
    }
    else
    {
        // User defined function
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        if (!ps_parse_procedure_or_function_call(compiler, block, call, function))
            TRACE_ERROR("FUNCTION_CALL");
    }

    PARSE_END("OK")
}

static bool ps_parse_constant_expression_numeric(ps_compiler *compiler, ps_ast_block *block, ps_value *constant,
                                                 bool negate)
{
    PARSE_BEGIN("CONSTANT_EXPRESSION_NUMERIC", "");
    (void)start_line;
    (void)start_column;

    switch (lexer->current_token.type)
    {
    case PS_TOKEN_INTEGER_VALUE:
        constant->type = &ps_system_integer;
        constant->data.i = negate ? -lexer->current_token.value.i : lexer->current_token.value.i;
        break;
    case PS_TOKEN_REAL_VALUE:
        constant->type = &ps_system_real;
        constant->data.r = negate ? -lexer->current_token.value.r : lexer->current_token.value.r;
        break;
    case PS_TOKEN_UNSIGNED_VALUE:
        if (negate && lexer->current_token.value.u > PS_INTEGER_MAX)
            RETURN_ERROR(PS_ERROR_OUT_OF_RANGE)
        constant->type = &ps_system_integer;
        constant->data.i =
                negate ? -(ps_integer)lexer->current_token.value.u : (ps_integer)lexer->current_token.value.u;
        break;
    default:
        RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
    }
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    PARSE_END("OK")
}

static bool ps_parse_constant_expression_identifier(ps_compiler *compiler, ps_ast_block *block, ps_value *constant,
                                                    bool negate)
{
    PARSE_BEGIN("CONSTANT_EXPRESSION_IDENTIFIER", "");
    (void)start_line;
    (void)start_column;

    ps_identifier identifier = {0};
    ps_ast_block *owner = NULL;
    ps_symbol *symbol = NULL;

    COPY_IDENTIFIER(identifier)
    if (!ps_compiler_find_symbol(compiler, block, identifier, false, &owner, &symbol))
        RETURN_ERROR(PS_ERROR_SYMBOL_NOT_FOUND);
    if (symbol->kind != PS_SYMBOL_KIND_CONSTANT)
        RETURN_ERROR(PS_ERROR_EXPECTED_CONSTANT);
    constant->type = symbol->value->type;
    constant->data = symbol->value->data;
    if (negate)
    {
        switch (ps_value_get_type(constant))
        {
        case PS_TYPE_INTEGER:
            constant->data.i = -constant->data.i;
            break;
        case PS_TYPE_UNSIGNED:
            if (constant->data.u > PS_INTEGER_MAX)
                RETURN_ERROR(PS_ERROR_OUT_OF_RANGE)
            constant->type = &ps_system_integer;
            constant->data.i = -(ps_integer)constant->data.u;
            break;
        case PS_TYPE_REAL:
            constant->type = &ps_system_real;
            constant->data.r = -constant->data.r;
            break;
        default:
            RETURN_ERROR(PS_ERROR_EXPECTED_NUMBER)
        }
    }
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    PARSE_END("OK")
}

/**
 * Parse constant expression:
 *        [ '-' | '+' ] INTEGER_VALUE
 *      | [ '-' | '+' ] REAL_VALUE
 *      | [ '-' | '+' ] IDENTIFIER
 *      | UNSIGNED_VALUE
 *      | CHAR_VALUE
 *      | BOOLEAN_VALUE
 *      | STRING_VALUE
 */
bool ps_parse_constant_expression(ps_compiler *compiler, ps_ast_block *block, ps_value *constant)
{
    PARSE_BEGIN("CONSTANT_EXPRESSION", "");
    (void)start_line;
    (void)start_column;

    bool negate = false;

    // For now only keep track of '-' so "Const Foo = -4;" or "Const Bar = -Foo;" work as expected
    if (lexer->current_token.type == PS_TOKEN_MINUS || lexer->current_token.type == PS_TOKEN_PLUS)
    {
        negate = lexer->current_token.type == PS_TOKEN_MINUS;
        READ_NEXT_TOKEN_OR_RETURN_FALSE
        if (lexer->current_token.type != PS_TOKEN_IDENTIFIER && lexer->current_token.type != PS_TOKEN_INTEGER_VALUE &&
            lexer->current_token.type != PS_TOKEN_REAL_VALUE && lexer->current_token.type != PS_TOKEN_UNSIGNED_VALUE)
            RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
    }

    switch (lexer->current_token.type)
    {
    case PS_TOKEN_INTEGER_VALUE:
    case PS_TOKEN_REAL_VALUE:
    case PS_TOKEN_UNSIGNED_VALUE:
        return ps_parse_constant_expression_numeric(compiler, block, constant, negate);
    case PS_TOKEN_CHAR_VALUE:
        constant->type = &ps_system_char;
        constant->data.c = lexer->current_token.value.c;
        break;
    case PS_TOKEN_BOOLEAN_VALUE:
        constant->type = &ps_system_boolean;
        constant->data.b = lexer->current_token.value.b;
        break;
    case PS_TOKEN_STRING_VALUE:
        constant->type = &ps_system_string;
        constant->data.s = ps_string_heap_create(compiler->string_heap, (char *)lexer->current_token.value.s->str);
        if (constant->data.s == NULL)
        {
            compiler->error = PS_ERROR_OUT_OF_MEMORY;
            TRACE_ERROR("STRING_VALUE")
        }
        break;
    case PS_TOKEN_IDENTIFIER:
        return ps_parse_constant_expression_identifier(compiler, block, constant, negate);
    default:
        RETURN_ERROR(PS_ERROR_UNEXPECTED_TOKEN)
    }
    READ_NEXT_TOKEN_OR_RETURN_FALSE

    PARSE_END("OK")
}
