/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <stdio.h>
#include <string.h>

#include "ps_array.h"
#include "ps_ast.h"
#include "ps_config.h"
#include "ps_frame_stack.h"
#include "ps_memory.h"
#include "ps_system.h"
#include "ps_tools.h"
#include "ps_value.h"

static bool check(bool condition, const char *name)
{
    printf("TEST VALUE: %s %s\n", name, condition ? "OK" : "FAILED!");
    return condition;
}

static bool string_equals(const ps_string *string, const char *expected)
{
    size_t expected_length = strlen(expected);
    return string != NULL && string->len == expected_length &&
           memcmp(string->str, expected, expected_length * sizeof(string->str[0])) == 0;
}

int main(void)
{
    bool ok = true;
    ps_ast_block *system = ps_system_alloc();

    printf("TEST VALUE: BEGIN\n");
    ps_value *dummy = ps_value_alloc(&ps_system_integer, (ps_value_data){.i = 0});
    ps_value_debug(stdout, "DUMMY=", dummy);
    ps_value_free(dummy);

    printf("TEST VALUE: INTEGER\n");
#if PS_BITNESS == 16
    ps_value *integer_value = ps_value_set_integer(NULL, -12345);
#else
    ps_value *integer_value = ps_value_set_integer(NULL, -1234567890);
#endif
    ps_value_debug(stdout, "I=", integer_value);
    ps_value_free(integer_value);

    printf("TEST VALUE: UNSIGNED\n");
#if PS_BITNESS == 16
    ps_value *unsigned_value = ps_value_set_unsigned(NULL, 0xDEAD);
#else
    ps_value *unsigned_value = ps_value_set_unsigned(NULL, 0xDEADBEEF);
#endif
    ps_value_debug(stdout, "U=", unsigned_value);
    ps_value_free(unsigned_value);

    printf("TEST VALUE: BOOLEAN\n");
    ps_value *boolean_true = ps_value_set_boolean(NULL, true);
    ps_value_debug(stdout, "B=", boolean_true);
    ps_value_free(boolean_true);
    ps_value *boolean_false = ps_value_set_boolean(NULL, false);
    ps_value_debug(stdout, "B=", boolean_false);
    ps_value_free(boolean_false);

    printf("TEST VALUE: CHAR\n");
    ps_value *char_value = ps_value_set_char(NULL, '@');
    ps_value_debug(stdout, "C=", char_value);
    ps_value_free(char_value);

    printf("TEST VALUE: REAL\n");
    ps_value *real_value = ps_value_set_real(NULL, (ps_real)3.141592653589793115997963468544185161590576171875);
    ps_value_debug(stdout, "R=", real_value);
    ps_value_free(real_value);

    printf("TEST VALUE: STRING COPY WITH REFERENCE COUNTING\n");
    ps_value *string_from = ps_value_set_string(NULL, ps_string_create("hello"));
    ps_value *copy1 = ps_value_alloc(&ps_system_string, (ps_value_data){.s = NULL});
    ps_value *copy2 = ps_value_alloc(&ps_system_string, (ps_value_data){.s = NULL});
    ps_value *copy3 = ps_value_alloc(&ps_system_string, (ps_value_data){.s = NULL});
    ps_value *other = ps_value_set_string(NULL, ps_string_create("other"));
    ps_value *char_value_x = ps_value_set_char(NULL, 'x');
    ok &= check(string_from != NULL && string_from->data.s != NULL && copy1 != NULL && copy2 != NULL && copy3 != NULL &&
                        other != NULL && other->data.s != NULL && char_value_x != NULL,
                "STRING COPY SETUP");
    if (string_from != NULL && string_from->data.s != NULL && copy1 != NULL && copy2 != NULL && copy3 != NULL &&
        other != NULL && other->data.s != NULL && char_value_x != NULL)
    {
        ok &= check(ps_value_copy(string_from, copy1, false) == PS_ERROR_NONE, "STRING COPY 1");
        ok &= check(copy1->data.s == string_from->data.s && string_equals(copy1->data.s, "hello"),
                    "STRING COPY 1 SHARES");
        ok &= check(copy1->data.s->ref == 2, "STRING COPY 1 REF COUNT");
        ok &= check(ps_value_copy(string_from, copy2, false) == PS_ERROR_NONE, "STRING COPY 2");
        ok &= check(copy2->data.s == copy1->data.s, "STRING COPY 2 SHARES");
        ok &= check(copy2->data.s->ref == 3, "STRING COPY 2 REF COUNT");
        ok &= check(ps_value_copy(other, copy1, false) == PS_ERROR_NONE, "STRING COPY OVERWRITE");
        ok &= check(string_equals(copy1->data.s, "other") && other->data.s->ref == 2, "STRING COPY OVERWRITE CONTENT");
        ok &= check(string_equals(copy2->data.s, "hello") && string_from->data.s->ref == 2,
                    "STRING COPY OVERWRITE KEEPS OTHER");
        ok &= check(ps_value_copy(string_from, copy3, false) == PS_ERROR_NONE, "STRING COPY 3");
        ok &= check(copy3->data.s == string_from->data.s && string_equals(copy3->data.s, "hello") &&
                            string_from->data.s->ref == 3,
                    "STRING COPY 3 SHARES");
        ok &= check(ps_value_copy(char_value_x, copy1, false) == PS_ERROR_NONE, "CHAR TO STRING");
        ok &= check(string_equals(copy1->data.s, "x") && other->data.s->ref == 1, "CHAR TO STRING CONTENT");
        ok &= check(ps_value_copy(char_value_x, copy1, false) == PS_ERROR_NONE, "CHAR TO STRING OVERWRITE");
        ok &= check(string_equals(copy1->data.s, "x"), "CHAR TO STRING OVERWRITE CONTENT");
    }
    ps_value_free(char_value_x);
    ps_value_free(other);
    ps_value_free(copy3);
    ps_value_free(copy2);
    ps_value_free(copy1);
    ps_value_free(string_from);

    printf("TEST VALUE: END\n");

    ps_system_free(system);
    printf("TEST VALUE %s\n", ok ? "OK" : "FAILED!");
    return ok ? EXIT_SUCCESS : EXIT_FAILURE;
}
