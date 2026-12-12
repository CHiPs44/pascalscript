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
#include "ps_string_heap.h"
#include "ps_system.h"
#include "ps_tools.h"
#include "ps_value.h"

static bool check(bool condition, const char *name)
{
    printf("TEST VALUE: %s %s\n", name, condition ? "OK" : "FAILED!");
    return condition;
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

    printf("TEST VALUE: STRING COPY WITH HEAP\n");
    ps_string_heap *heap = ps_string_heap_alloc(4, 2);
    ps_value *string_from = ps_value_set_string(NULL, ps_string_create("hello"));
    ps_value *copy1 = ps_value_alloc(&ps_system_string, (ps_value_data){.s = NULL});
    ps_value *copy2 = ps_value_alloc(&ps_system_string, (ps_value_data){.s = NULL});
    ps_value *copy3 = ps_value_alloc(&ps_system_string, (ps_value_data){.s = NULL});
    ps_value *other = ps_value_set_string(NULL, ps_string_create("other"));
    ps_value *char_value_x = ps_value_set_char(NULL, 'x');
    ok &= check(heap != NULL && string_from != NULL && copy1 != NULL && copy2 != NULL && copy3 != NULL &&
                        other != NULL && char_value_x != NULL,
                "STRING COPY SETUP");
    if (heap != NULL && string_from != NULL && copy1 != NULL && copy2 != NULL && copy3 != NULL && other != NULL &&
        char_value_x != NULL)
    {
        // First copy: interns a copy of the source content, value owns a heap reference
        ok &= check(ps_value_copy(string_from, copy1, false, heap) == PS_ERROR_NONE, "STRING COPY 1");
        ok &= check(copy1->data.s != NULL && copy1->data.s != string_from->data.s, "STRING COPY 1 FLAGS");
        ok &= check(strcmp((char *)copy1->data.s->str, "hello") == 0, "STRING COPY 1 CONTENT");
        // Second copy: shares the same heap entry (ref_count 2)
        ok &= check(ps_value_copy(string_from, copy2, false, heap) == PS_ERROR_NONE, "STRING COPY 2");
        ok &= check(copy2->data.s == copy1->data.s, "STRING COPY 2 SHARES ENTRY");
        size_t refs = 0;
        for (size_t i = 0; i < heap->size; i++)
            if (heap->data[i].string == copy1->data.s)
                refs = heap->data[i].ref_count;
        ok &= check(refs == 2, "STRING COPY 2 REF COUNT");
        // Overwriting copy1 releases one reference, copy2 keeps the string alive
        ok &= check(ps_value_copy(other, copy1, false, heap) == PS_ERROR_NONE, "STRING COPY OVERWRITE");
        ok &= check(strcmp((char *)copy1->data.s->str, "other") == 0, "STRING COPY OVERWRITE CONTENT");
        ok &= check(copy2->data.s != NULL && strcmp((char *)copy2->data.s->str, "hello") == 0,
                    "STRING COPY OVERWRITE KEEPS OTHER");
        // NULL heap: legacy mode, the pointer is shared and ownership stays with the source
        ok &= check(ps_value_copy(string_from, copy3, false, NULL) == PS_ERROR_NONE, "STRING COPY NO HEAP");
        ok &= check(copy3->data.s == string_from->data.s, "STRING COPY NO HEAP SHARES");
        ok &= check(strcmp((char *)copy3->data.s->str, "hello") == 0, "STRING COPY NO HEAP CONTENT");
        // Char => String through the heap
        ok &= check(ps_value_copy(char_value_x, copy1, false, heap) == PS_ERROR_NONE, "CHAR TO STRING");
        ok &= check(strcmp((char *)copy1->data.s->str, "x") == 0, "CHAR TO STRING CONTENT");
        // Reusing the destination with a different type must release its string first
        ok &= check(ps_value_copy(char_value_x, copy1, false, NULL) == PS_ERROR_NONE, "CHAR TO STRING NO HEAP");
        ok &= check(strcmp((char *)copy1->data.s->str, "x") == 0, "CHAR TO STRING NO HEAP CONTENT");
    }
    ps_value_free(char_value_x);
    // Standalone strings created by ps_value_set_string and by the NULL-heap
    // char => string path are not heap-owned: free them before ps_value_free
    // nullifies the pointers (the owner frees them, see ps_execute_read.c)
    ps_string_free(other->data.s);
    other->data.s = NULL;
    ps_value_free(other);
    copy3->data.s = NULL; // legacy share: the source value owns the string
    ps_value_free(copy3);
    ps_value_free(copy2);          // heap-owned "hello": released by ps_string_heap_free below
    ps_string_free(copy1->data.s); // standalone 'x' from CHAR TO STRING NO HEAP
    copy1->data.s = NULL;
    ps_value_free(copy1);
    ps_string_free(string_from->data.s);
    string_from->data.s = NULL;
    ps_value_free(string_from);
    ps_string_heap_free(heap);

    printf("TEST VALUE: END\n");

    ps_system_free(system);
    printf("TEST VALUE %s\n", ok ? "OK" : "FAILED!");
    return ok ? EXIT_SUCCESS : EXIT_FAILURE;
}
