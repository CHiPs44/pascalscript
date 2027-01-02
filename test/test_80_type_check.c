/*
    This file is part of the PascalScript Pascal compiler.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "ps_ast.h"
#include "ps_compiler.h"
#include "ps_error.h"
#include "ps_string_heap.h"
#include "ps_system.h"

ps_ast_block *system_block = NULL;
ps_string_heap *string_heap = NULL;

typedef struct
{
    const char *title;
    char *source;
    bool expected_success;
    ps_error expected_error;
} type_check_test;

static bool compile_test(const type_check_test *test)
{
    printf("TEST TYPE CHECK: %s\n", test->title);
    ps_compiler *compiler = ps_compiler_alloc(system_block, string_heap);
    if (compiler == NULL)
        return false;

    ps_ast_block *program = NULL;
    bool compiled = ps_compiler_load_string(compiler, test->source, strlen(test->source)) &&
                    ps_compiler_compile(compiler, &program) && compiler->error == PS_ERROR_NONE;
    bool passed =
            compiled == test->expected_success && (test->expected_success || compiler->error == test->expected_error);
    if (!passed)
        fprintf(stderr, "%s: expected compile %s (error %d), got %s (error %d)\n", test->title,
                test->expected_success ? "success" : "failure", test->expected_error, compiled ? "success" : "failure",
                compiler->error);

    ps_ast_free_node((ps_ast_node *)program);
    ps_compiler_free(compiler);
    return passed;
}

static const type_check_test tests[] = {
        {
                .title = "For loop rejects mismatched start type",
                .source = "Program P;\n"
                          "Var\n"
                          "    B: Boolean;\n"
                          "Begin\n"
                          "    For B := 1 To 3 Do\n"
                          "        ;\n"
                          "End.\n",
                .expected_success = false,
                .expected_error = PS_ERROR_TYPE_MISMATCH,
        },
        {
                .title = "For loop rejects mismatched finish type",
                .source = "Program P;\n"
                          "Var\n"
                          "    B: Boolean;\n"
                          "Begin\n"
                          "    For B := True To 3 Do\n"
                          "        ;\n"
                          "End.\n",
                .expected_success = false,
                .expected_error = PS_ERROR_TYPE_MISMATCH,
        },
        {
                .title = "For loop accepts integer control variable",
                .source = "Program P;\n"
                          "Var\n"
                          "    I: Integer;\n"
                          "Begin\n"
                          "    For I := 1 To 3 Do\n"
                          "        ;\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "For loop accepts subrange control variable",
                .source = "Program P;\n"
                          "Type\n"
                          "    S = 1..3;\n"
                          "Var\n"
                          "    I: S;\n"
                          "Begin\n"
                          "    For I := 1 To 3 Do\n"
                          "        ;\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "For loop accepts unsigned control variable",
                .source = "Program P;\n"
                          "Var\n"
                          "    U: Unsigned;\n"
                          "Begin\n"
                          "    For U := 0 To 3 Do\n"
                          "        ;\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "Inc rejects real variable",
                .source = "Program P;\n"
                          "Var\n"
                          "    X: Real;\n"
                          "Begin\n"
                          "    Inc(X);\n"
                          "End.\n",
                .expected_success = false,
                .expected_error = PS_ERROR_EXPECTED_ORDINAL,
        },
        {
                .title = "Dec rejects real variable",
                .source = "Program P;\n"
                          "Var\n"
                          "    X: Real;\n"
                          "Begin\n"
                          "    Dec(X);\n"
                          "End.\n",
                .expected_success = false,
                .expected_error = PS_ERROR_EXPECTED_ORDINAL,
        },
        {
                .title = "Inc accepts integer variable",
                .source = "Program P;\n"
                          "Var\n"
                          "    X: Integer;\n"
                          "Begin\n"
                          "    Inc(X);\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "Dec accepts integer variable",
                .source = "Program P;\n"
                          "Var\n"
                          "    X: Integer;\n"
                          "Begin\n"
                          "    Dec(X);\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "Inc accepts integer amount",
                .source = "Program P;\n"
                          "Var\n"
                          "    X: Integer;\n"
                          "Begin\n"
                          "    Inc(X, 2);\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "Inc accepts unsigned amount",
                .source = "Program P;\n"
                          "Var\n"
                          "    X: Integer;\n"
                          "    U: Unsigned;\n"
                          "Begin\n"
                          "    Inc(X, U);\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "Inc rejects real amount",
                .source = "Program P;\n"
                          "Var\n"
                          "    X: Integer;\n"
                          "Begin\n"
                          "    Inc(X, 1.0);\n"
                          "End.\n",
                .expected_success = false,
                .expected_error = PS_ERROR_UNEXPECTED_TYPE,
        },
        {
                .title = "Inc accepts array element",
                .source = "Program P;\n"
                          "Var\n"
                          "    A: Array[1..2] Of Integer;\n"
                          "Begin\n"
                          "    Inc(A[1]);\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "Inc accepts array element with amount",
                .source = "Program P;\n"
                          "Var\n"
                          "    A: Array[1..2] Of Integer;\n"
                          "Begin\n"
                          "    Inc(A[1], 2);\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "Randomize rejects char",
                .source = "Program P;\n"
                          "Begin\n"
                          "    Randomize('A');\n"
                          "End.\n",
                .expected_success = false,
                .expected_error = PS_ERROR_EXPECTED_ORDINAL,
        },
        {
                .title = "Concat accepts one char",
                .source = "Program P;\n"
                          "Begin\n"
                          "    WriteLn(Concat('A'));\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "Concat accepts multiple chars",
                .source = "Program P;\n"
                          "Begin\n"
                          "    WriteLn(Concat('A', 'B', 'C'));\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "Concat accepts maximum arguments",
                .source = "Program P;\n"
                          "Begin\n"
                          "    WriteLn(Concat(\n"
                          "        'AA', 'BB', 'CC', 'DD', 'EE', 'FF', 'GG', 'HH',\n"
                          "        'II', 'JJ', 'KK', 'LL', 'MM', 'NN', 'OO', 'PP'\n"
                          "    ));\n"
                          "End.\n",
                .expected_success = true,
                .expected_error = PS_ERROR_NONE,
        },
        {
                .title = "Concat rejects non-char argument",
                .source = "Program P;\n"
                          "Begin\n"
                          "    WriteLn(Concat(1));\n"
                          "End.\n",
                .expected_success = false,
                .expected_error = PS_ERROR_EXPECTED_CHAR_OR_STRING,
        },
        {
                .title = "Concat rejects zero arguments",
                .source = "Program P;\n"
                          "Begin\n"
                          "    WriteLn(Concat());\n"
                          "End.\n",
                .expected_success = false,
                .expected_error = PS_ERROR_PARAMETER_COUNT_MISMATCH,
        },
        {
                .title = "Concat rejects too many arguments",
                .source = "Program P;\n"
                          "Begin\n"
                          "    WriteLn(Concat(\n"
                          "        'AA', 'BB', 'CC', 'DD', 'EE', 'FF', 'GG', 'HH',\n"
                          "        'II', 'JJ', 'KK', 'LL', 'MM', 'NN', 'OO', 'PP',\n"
                          "        'QQ'\n"
                          "    ));\n"
                          "End.\n",
                .expected_success = false,
                .expected_error = PS_ERROR_TOO_MANY_ARGUMENTS,
        },
};

int main(void)
{
    system_block = ps_system_alloc();
    string_heap = ps_string_heap_alloc(8, 4);
    if (system_block == NULL || string_heap == NULL)
    {
        ps_string_heap_free(string_heap);
        ps_system_free(system_block);
        return EXIT_FAILURE;
    }

    bool passed = true;
    for (size_t i = 0; i < sizeof(tests) / sizeof(tests[0]); i++)
    {
        if (!compile_test(&tests[i]))
            passed = false;
    }

    ps_string_heap_free(string_heap);
    ps_system_free(system_block);
    return passed ? EXIT_SUCCESS : EXIT_FAILURE;
}
