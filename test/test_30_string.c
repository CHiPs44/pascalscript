/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "ps_memory.h"
#include "ps_string.h"
#include "ps_tools.h"

static bool test_alloc(void)
{
    printf("TEST STRINGS: ALLOC\n");
    ps_string *s = ps_string_alloc(PS_STRING_MAX_LEN, NULL);
    if (s != NULL)
        ps_string_debug(stdout, "s  ", s);
    bool ok = s != NULL && s->max == PS_STRING_MAX_LEN;
    printf("TEST STRINGS: ALLOC %s\n\n", ok ? "OK" : "FAILED!");
    ps_string_free(s);
    return ok;
}

static bool test_set(void)
{
    printf("TEST STRINGS: SET\n");
    //                    12345678901234567890123456789012345678901234
    ps_string *s = ps_string_alloc(PS_STRING_MAX_LEN, NULL);
    bool ok = s != NULL && ps_string_set(s, 44, "The Quick Brown Fox Jumps Over The Lazy Dog!") != NULL && s->len == 44;
    if (s != NULL)
        ps_string_debug(stdout, "s  ", s);
    printf("TEST STRINGS: SET %s\n\n", ok ? "OK" : "FAILED!");
    ps_string_free(s);
    return ok;
}

static bool test_concat(void)
{
    printf("TEST STRINGS: CONCAT\n");
    //                                123456789012345678901234s
    ps_string *s1 = ps_string_create("The Quick Brown Fox ");
    ps_string *s2 = ps_string_create("Jumps Over The Lazy Dog!");
    ps_string *s3 = s1 != NULL && s2 != NULL ? ps_string_concat(s1, s2) : NULL;
    if (s1 != NULL)
        ps_string_debug(stdout, "s1 ", s1);
    if (s2 != NULL)
        ps_string_debug(stdout, "s2 ", s2);
    if (s3 != NULL)
        ps_string_debug(stdout, "s3 ", s3);
    bool ok = s3 != NULL && s3->len == 44;
    printf("TEST STRINGS: CONCAT %s\n\n", ok ? "OK" : "FAILED!");
    ps_string_free(s3);
    ps_string_free(s2);
    ps_string_free(s1);
    return ok;
}

static bool test_substring(void)
{
    printf("TEST STRINGS: SUBSTRING\n");
    ps_string *s = ps_string_alloc(PS_STRING_MAX_LEN, NULL);
    bool source_ok = s != NULL && ps_string_set(s, 44, "The Quick Brown Fox Jumps Over The Lazy Dog!") != NULL;
    ps_string *s4 = source_ok ? ps_string_copy(s, 11, 5) : NULL;
    if (s4 != NULL)
        ps_string_debug(stdout, "s4 ", s4);
    bool ok = s4 != NULL && s4->len == 5 && memcmp(s4->str, "Brown", s4->len) == 0;
    printf("TEST STRINGS: SUBSTRING %s\n\n", ok ? "OK" : "FAILED!");
    ps_string_free(s4);
    ps_string_free(s);
    return ok;
}

static bool test_compare_different(void)
{
    printf("TEST STRINGS: COMPARE DIFFERENT\n");
    ps_string *s1 = ps_string_create("The Quick Brown Fox ");
    ps_string *s2 = ps_string_create("Jumps Over The Lazy Dog!");
    int test = s1 != NULL && s2 != NULL ? ps_string_compare(s1, s2) : 0;
    if (s1 != NULL)
        ps_string_debug(stdout, "s1 ", s1);
    if (s2 != NULL)
        ps_string_debug(stdout, "s2 ", s2);
    printf("TEST STRINGS: COMPARE s1 vs s2: %d\n", test);
    bool ok = s1 != NULL && s2 != NULL && test > 0;
    printf("TEST STRINGS: COMPARE %s (%d)\n\n", ok ? "OK" : "FAILED!", test);
    ps_string_free(s2);
    ps_string_free(s1);
    return ok;
}

static bool test_compare_same(void)
{
    printf("TEST STRINGS: COMPARE SAME\n");
    ps_string *s1 = ps_string_create("The Quick Brown Fox ");
    int test = s1 != NULL ? ps_string_compare(s1, s1) : 1;
    if (s1 != NULL)
    {
        ps_string_debug(stdout, "s1 ", s1);
        ps_string_debug(stdout, "s1 ", s1);
    }
    printf("TEST STRINGS: COMPARE s1 vs s1: %d\n", test);
    bool ok = s1 != NULL && test == 0;
    printf("TEST STRINGS: COMPARE %s (%d)\n\n", ok ? "OK" : "FAILED!", test);
    ps_string_free(s1);
    return ok;
}

int main(void)
{
    printf("TEST STRINGS: BEGIN\n\n");

    bool failed = false;
    if (!test_alloc())
        failed = true;
    if (!test_set())
        failed = true;
    if (!test_concat())
        failed = true;
    if (!test_substring())
        failed = true;
    if (!test_compare_different())
        failed = true;
    if (!test_compare_same())
        failed = true;

    if (failed)
        printf("TEST STRINGS: FAILED!\n");
    else
        printf("TEST STRINGS: END\n");

    return failed ? EXIT_FAILURE : EXIT_SUCCESS;
}
