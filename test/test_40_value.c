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

static bool test_dummy(void)
{
    printf("TEST VALUE: DUMMY\n");
    ps_value *dummy = ps_value_alloc(&ps_system_integer, (ps_value_data){.i = 0});
    if (dummy != NULL)
        ps_value_debug(stdout, "DUMMY=", dummy);
    bool ok = check(dummy != NULL && ps_value_is_integer(dummy) && dummy->data.i == 0, "DUMMY");
    ps_value_free(dummy);
    return ok;
}

static bool test_integer(void)
{
    printf("TEST VALUE: INTEGER\n");
#if PS_BITNESS == 16
    const ps_integer expected = -12345;
#else
    const ps_integer expected = -1234567890;
#endif
    ps_value *integer_value = ps_value_set_integer(NULL, expected);
    if (integer_value != NULL)
        ps_value_debug(stdout, "I=", integer_value);
    bool ok = check(integer_value != NULL && ps_value_is_integer(integer_value) && integer_value->data.i == expected,
                    "INTEGER");
    ps_value_free(integer_value);
    return ok;
}

static bool test_unsigned(void)
{
    printf("TEST VALUE: UNSIGNED\n");
#if PS_BITNESS == 16
    const ps_unsigned expected = 0xDEAD;
#else
    const ps_unsigned expected = 0xDEADBEEF;
#endif
    ps_value *unsigned_value = ps_value_set_unsigned(NULL, expected);
    if (unsigned_value != NULL)
        ps_value_debug(stdout, "U=", unsigned_value);
    bool ok =
            check(unsigned_value != NULL && ps_value_is_unsigned(unsigned_value) && unsigned_value->data.u == expected,
                  "UNSIGNED");
    ps_value_free(unsigned_value);
    return ok;
}

static bool test_boolean(void)
{
    printf("TEST VALUE: BOOLEAN\n");
    ps_value *boolean_true = ps_value_set_boolean(NULL, true);
    if (boolean_true != NULL)
        ps_value_debug(stdout, "B=", boolean_true);
    bool ok = check(boolean_true != NULL && ps_value_is_boolean(boolean_true) && boolean_true->data.b, "BOOLEAN TRUE");
    ps_value_free(boolean_true);
    ps_value *boolean_false = ps_value_set_boolean(NULL, false);
    if (boolean_false != NULL)
        ps_value_debug(stdout, "B=", boolean_false);
    ok &= check(boolean_false != NULL && ps_value_is_boolean(boolean_false) && !boolean_false->data.b, "BOOLEAN FALSE");
    ps_value_free(boolean_false);
    return ok;
}

static bool test_char(void)
{
    printf("TEST VALUE: CHAR\n");
    ps_value *char_value = ps_value_set_char(NULL, '@');
    if (char_value != NULL)
        ps_value_debug(stdout, "C=", char_value);
    bool ok = check(char_value != NULL && ps_value_is_char(char_value) && char_value->data.c == '@', "CHAR");
    ps_value_free(char_value);
    return ok;
}

static bool test_real(void)
{
    printf("TEST VALUE: REAL\n");
    const ps_real expected = (ps_real)3.141592653589793115997963468544185161590576171875;
    ps_value *real_value = ps_value_set_real(NULL, expected);
    if (real_value != NULL)
        ps_value_debug(stdout, "R=", real_value);
    bool ok = check(real_value != NULL && ps_value_is_real(real_value) && real_value->data.r == expected, "REAL");
    ps_value_free(real_value);
    return ok;
}

static ps_value *create_string_value(const char *text)
{
    ps_string *string = ps_string_create(text);
    if (string == NULL)
        return NULL;
    ps_value *value = ps_value_set_string(NULL, string);
    if (value == NULL)
        ps_string_free(string);
    return value;
}

static bool test_string_copy_shares_references(void)
{
    printf("TEST VALUE: STRING COPY SHARES REFERENCES\n");
    bool ok = true;
    ps_value *string_from = create_string_value("hello");
    ps_value *copy1 = ps_value_alloc(&ps_system_string, (ps_value_data){.s = NULL});
    ps_value *copy2 = ps_value_alloc(&ps_system_string, (ps_value_data){.s = NULL});
    ps_value *copy3 = ps_value_alloc(&ps_system_string, (ps_value_data){.s = NULL});
    bool ready = string_from != NULL && ps_value_is_string(string_from) && string_from->data.s != NULL &&
                 copy1 != NULL && ps_value_is_string(copy1) && copy2 != NULL && ps_value_is_string(copy2) &&
                 copy3 != NULL && ps_value_is_string(copy3);
    ok &= check(ready, "STRING COPY SHARES REFERENCES SETUP");
    if (ready)
    {
        ok &= check(string_equals(string_from->data.s, "hello"), "STRING COPY SOURCE");
        ok &= check(ps_value_copy(string_from, copy1, false) == PS_ERROR_NONE, "STRING COPY 1");
        ok &= check(copy1->data.s != NULL && copy1->data.s == string_from->data.s &&
                            string_equals(copy1->data.s, "hello"),
                    "STRING COPY 1 SHARES");
        ok &= check(copy1->data.s != NULL && copy1->data.s->ref == 2, "STRING COPY 1 REF COUNT");
        ok &= check(ps_value_copy(string_from, copy2, false) == PS_ERROR_NONE, "STRING COPY 2");
        ok &= check(copy2->data.s != NULL && copy2->data.s == string_from->data.s, "STRING COPY 2 SHARES");
        ok &= check(copy2->data.s != NULL && copy2->data.s->ref == 3, "STRING COPY 2 REF COUNT");
        ok &= check(ps_value_copy(string_from, copy3, false) == PS_ERROR_NONE, "STRING COPY 3");
        ok &= check(copy3->data.s != NULL && copy3->data.s == string_from->data.s &&
                            string_equals(copy3->data.s, "hello") && string_from->data.s->ref == 4,
                    "STRING COPY 3 SHARES");
    }
    ps_value_free(copy3);
    ps_value_free(copy2);
    ps_value_free(copy1);
    ps_value_free(string_from);
    return ok;
}

static bool test_string_copy_overwrites_destination(void)
{
    printf("TEST VALUE: STRING COPY OVERWRITES DESTINATION\n");
    bool ok = true;
    ps_value *destination = create_string_value("hello");
    ps_value *preserved = ps_value_alloc(&ps_system_string, (ps_value_data){.s = NULL});
    ps_value *replacement = create_string_value("other");
    bool ready = destination != NULL && ps_value_is_string(destination) && destination->data.s != NULL &&
                 preserved != NULL && ps_value_is_string(preserved) && replacement != NULL &&
                 ps_value_is_string(replacement) && replacement->data.s != NULL;
    ok &= check(ready, "STRING COPY OVERWRITE SETUP");
    if (ready)
    {
        ok &= check(ps_value_copy(destination, preserved, false) == PS_ERROR_NONE, "STRING COPY PRESERVE SOURCE");
        ok &= check(preserved->data.s == destination->data.s && preserved->data.s->ref == 2,
                    "STRING COPY PRESERVED REFERENCE");
        ok &= check(ps_value_copy(replacement, destination, false) == PS_ERROR_NONE, "STRING COPY OVERWRITE");
        ok &= check(string_equals(destination->data.s, "other") && replacement->data.s->ref == 2,
                    "STRING COPY OVERWRITE CONTENT");
        ok &= check(string_equals(preserved->data.s, "hello") && preserved->data.s->ref == 1,
                    "STRING COPY OVERWRITE RELEASES OLD REFERENCE");
    }
    ps_value_free(replacement);
    ps_value_free(preserved);
    ps_value_free(destination);
    return ok;
}

static bool test_char_copy_to_string(void)
{
    printf("TEST VALUE: CHAR COPY TO STRING\n");
    bool ok = true;
    ps_value *destination = ps_value_alloc(&ps_system_string, (ps_value_data){.s = NULL});
    ps_value *old_string = create_string_value("other");
    ps_value *char_value = ps_value_set_char(NULL, 'x');
    bool ready = destination != NULL && ps_value_is_string(destination) && old_string != NULL &&
                 ps_value_is_string(old_string) && old_string->data.s != NULL && char_value != NULL &&
                 ps_value_is_char(char_value) && char_value->data.c == 'x';
    ok &= check(ready, "CHAR COPY TO STRING SETUP");
    if (ready)
    {
        ok &= check(ps_value_copy(old_string, destination, false) == PS_ERROR_NONE, "STRING COPY INITIAL VALUE");
        ok &= check(old_string->data.s->ref == 2, "STRING COPY INITIAL REF COUNT");
        ok &= check(ps_value_copy(char_value, destination, false) == PS_ERROR_NONE, "CHAR TO STRING");
        ok &= check(string_equals(destination->data.s, "x") && old_string->data.s->ref == 1,
                    "CHAR TO STRING CONTENT AND RELEASE");
        ok &= check(ps_value_copy(char_value, destination, false) == PS_ERROR_NONE, "CHAR TO STRING OVERWRITE");
        ok &= check(string_equals(destination->data.s, "x"), "CHAR TO STRING OVERWRITE CONTENT");
    }
    ps_value_free(char_value);
    ps_value_free(old_string);
    ps_value_free(destination);
    return ok;
}

int main(void)
{
    ps_ast_block *system = ps_system_alloc();

    printf("TEST VALUE: BEGIN\n");
    bool ok = check(system != NULL, "SYSTEM SETUP");
    if (system == NULL)
    {
        printf("TEST VALUE: FAILED!\n");
        return EXIT_FAILURE;
    }

    if (!test_dummy())
        ok = false;
    if (!test_integer())
        ok = false;
    if (!test_unsigned())
        ok = false;
    if (!test_boolean())
        ok = false;
    if (!test_char())
        ok = false;
    if (!test_real())
        ok = false;
    if (!test_string_copy_shares_references())
        ok = false;
    if (!test_string_copy_overwrites_destination())
        ok = false;
    if (!test_char_copy_to_string())
        ok = false;

    printf("TEST VALUE: END\n");

    ps_system_free(system);
    printf("TEST VALUE %s\n", ok ? "OK" : "FAILED!");
    return ok ? EXIT_SUCCESS : EXIT_FAILURE;
}
