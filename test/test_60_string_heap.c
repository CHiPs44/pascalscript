/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2026 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "ps_string_heap.h"

static bool check(bool condition, const char *name)
{
    printf("TEST STRING HEAP: %s %s\n", name, condition ? "OK" : "FAILED!");
    return condition;
}

static bool string_equals(const ps_string *string, const char *expected)
{
    size_t expected_length = strlen(expected);
    return string != NULL && string->len == expected_length &&
           memcmp(string->str, expected, expected_length * sizeof(string->str[0])) == 0;
}

static bool test_alloc(void)
{
    ps_string_heap *heap = ps_string_heap_alloc(2, 1);
    bool ok = check(heap != NULL && heap->size == 2 && heap->more == 1 && heap->used == 0, "ALLOC");
    ps_string_heap_free(heap);
    return ok;
}

static bool test_grow(void)
{
    bool ok = check(!ps_string_heap_grow(NULL), "GROW NULL");
    ps_string_heap *heap = ps_string_heap_alloc(2, 1);
    ok &= check(heap != NULL, "GROW SETUP");
    if (heap != NULL)
        ok &= check(ps_string_heap_grow(heap) && heap->size == 3 && heap->used == 0, "GROW");
    ps_string_heap_free(heap);
    return ok;
}

static bool test_add_and_create_duplicates(void)
{
    bool ok = true;
    ps_string_heap *heap = ps_string_heap_alloc(4, 2);
    ps_string *alpha = ps_string_create("alpha");
    ps_string *duplicate = ps_string_create("alpha");
    bool ready = heap != NULL && alpha != NULL && duplicate != NULL;
    ok &= check(ready, "ADD DUPLICATE SETUP");
    bool alpha_added = false;
    bool duplicate_consumed = false;
    if (ready)
    {
        alpha_added = ps_string_heap_add(heap, alpha) == alpha;
        ok &= check(alpha_added && heap->used == 1, "ADD");
        if (alpha_added)
        {
            ok &= check(ps_string_heap_add(heap, alpha) == alpha && heap->used == 1 && alpha->ref == PS_STRING_REF_PERM,
                        "ADD SAME POINTER");
            const ps_string *canonical = ps_string_heap_add(heap, duplicate);
            duplicate_consumed = canonical != NULL;
            ok &= check(canonical == alpha, "ADD DUPLICATE VALUE");
            ok &= check(ps_string_heap_create(heap, "alpha") == alpha, "CREATE DUPLICATE");
            const ps_string *created = ps_string_heap_create(heap, "beta");
            ok &= check(string_equals(created, "beta") && heap->used == 2, "CREATE NEW");
        }
    }
    if (!alpha_added)
        ps_string_free(alpha);
    if (!duplicate_consumed)
        ps_string_free(duplicate);
    ps_string_heap_free(heap);
    return ok;
}

static bool test_add_and_create_grow(void)
{
    bool ok = true;
    ps_string_heap *heap = ps_string_heap_alloc(2, 1);
    ok &= check(heap != NULL, "AUTOMATIC GROW SETUP");
    if (heap != NULL)
    {
        const ps_string *first = ps_string_heap_create(heap, "gamma");
        const ps_string *second = ps_string_heap_create(heap, "delta");
        ok &= check(string_equals(first, "gamma") && string_equals(second, "delta") && heap->used == 2 &&
                            heap->size == 2,
                    "ADD BEFORE AUTOMATIC GROW");
        ps_string *third = ps_string_create("epsilon");
        const ps_string *added = ps_string_heap_add(heap, third);
        bool third_consumed = added != NULL;
        ok &= check(added == third && heap->size == 3 && heap->used == 3, "ADD AUTOMATIC GROW");
        if (!third_consumed)
            ps_string_free(third);
        const ps_string *created = ps_string_heap_create(heap, "new");
        ok &= check(string_equals(created, "new") && heap->size == 4 && heap->used == 4, "CREATE ANOTHER WITH GROW");
    }
    ps_string_heap_free(heap);
    return ok;
}

static bool test_default_allocation_and_growth(void)
{
    ps_string_heap *heap = ps_string_heap_alloc(0, 0);
    bool ok = check(heap != NULL && heap->size == PS_STRING_HEAP_SIZE && heap->more == PS_STRING_HEAP_SIZE,
                    "ALLOC DEFAULTS");
    if (heap != NULL)
    {
        ok &= check(ps_string_heap_grow(heap) && heap->size == 2 * PS_STRING_HEAP_SIZE, "GROW DEFAULTS");
        heap->more = 0;
        ok &= check(!ps_string_heap_grow(heap), "GROW WITHOUT MORE");
    }
    ps_string_heap_free(heap);
    return ok;
}

static bool test_create_invalid_inputs(void)
{
    bool ok = true;
    errno = 0;
    ok &= check(ps_string_heap_create(NULL, "invalid") == NULL && errno == EINVAL, "CREATE NULL HEAP");

    ps_string_heap *heap = ps_string_heap_alloc(2, 1);
    ok &= check(heap != NULL, "CREATE INVALID SETUP");
    if (heap != NULL)
    {
        errno = 0;
        ok &= check(ps_string_heap_create(heap, NULL) == NULL && errno == EINVAL, "CREATE NULL VALUE");

        char too_long[PS_STRING_MAX_LEN + 2];
        memset(too_long, 'x', sizeof(too_long) - 1);
        too_long[sizeof(too_long) - 1] = '\0';
        errno = 0;
        ok &= check(ps_string_heap_create(heap, too_long) == NULL && errno == EINVAL, "CREATE TOO LONG");
    }
    ps_string_heap_free(heap);
    return ok;
}

static bool test_add_invalid_inputs(void)
{
    bool ok = true;
    ps_string_heap *heap = ps_string_heap_alloc(2, 1);
    ps_string *orphan = ps_string_create("orphan");
    ok &= check(heap != NULL && orphan != NULL, "ADD INVALID SETUP");
    errno = 0;
    ok &= check(orphan != NULL && ps_string_heap_add(NULL, orphan) == NULL && errno == EINVAL, "ADD NULL HEAP");
    ps_string_free(orphan);
    errno = 0;
    ok &= check(ps_string_heap_add(heap, NULL) == NULL && errno == EINVAL, "ADD NULL STRING");
    ps_string_heap_free(heap);
    return ok;
}

static bool test_dump(void)
{
    bool ok = true;
    ps_string_heap *heap = ps_string_heap_alloc(2, 1);
    const char *entries[] = {"one", "two", "three", "four", "five"};
    ok &= check(heap != NULL, "DUMP SETUP");
    for (size_t i = 0; i < sizeof(entries) / sizeof(entries[0]); i++)
        ok &= check(ps_string_heap_create(heap, entries[i]) != NULL, "DUMP HEAP ENTRY");
    ok &= check(heap != NULL && heap->size == 5 && heap->used == 5, "DUMP HEAP STATE");
    FILE *dump = tmpfile();
    ok &= check(dump != NULL, "DUMP FILE");
    if (dump != NULL && heap != NULL)
    {
        ps_string_heap_dump(dump, heap);
        rewind(dump);
        char output[1024] = {0};
        size_t count = fread(output, 1, sizeof(output) - 1, dump);
        output[count] = '\0';
        ok &= check(strstr(output, "String Heap: size=5, used=5, more=1") != NULL &&
                            strstr(output, "Free slots: OK, Used slots: OK") != NULL,
                    "DUMP CONTENT");
        fclose(dump);
    }
    ps_string_heap_free(heap);
    return ok;
}

static bool test_free_null(void)
{
    ps_string_heap_dump(NULL, NULL);
    return check(ps_string_heap_free(NULL) == NULL, "FREE NULL");
}

static bool test_free_string(void)
{
    bool ok = true;
    ps_string_heap *removal_heap = ps_string_heap_alloc(8, 2);
    ps_string *removed = ps_string_heap_create(removal_heap, "remove me");
    ps_string *unknown = ps_string_create("not in heap");
    ok &= check(removal_heap != NULL && removed != NULL && unknown != NULL, "FREE STRING SETUP");
    if (removal_heap != NULL && removed != NULL && unknown != NULL)
    {
        ok &= check(!ps_string_heap_free_string(NULL, removed), "FREE STRING NULL HEAP");
        ok &= check(!ps_string_heap_free_string(removal_heap, NULL), "FREE STRING NULL VALUE");
        ok &= check(!ps_string_heap_free_string(removal_heap, unknown), "FREE STRING UNKNOWN");
        // Heap insertion marks entries permanent; make this one releasable for the removal check.
        removed->ref = 1;
        ok &= check(ps_string_heap_free_string(removal_heap, removed) && removal_heap->used == 0, "FREE STRING");
        ps_string_free(unknown);
    }
    else
    {
        ps_string_free(unknown);
    }
    ps_string_heap_free(removal_heap);
    return ok;
}

static bool test_free_string_reference_count(void)
{
    bool ok = true;
    ps_string_heap *ref_heap = ps_string_heap_alloc(4, 2);
    ps_string *r1 = ps_string_create("retained");
    ok &= check(ref_heap != NULL && r1 != NULL, "REF COUNT SETUP");
    bool r1_added = false;
    if (ref_heap != NULL && r1 != NULL)
    {
        r1_added = ps_string_heap_add(ref_heap, r1) == r1;
        ok &= check(r1_added && ref_heap->used == 1, "ADD REF COUNT STRING");
        if (r1_added)
        {
            r1->ref = 2;
            ok &= check(ps_string_heap_free_string(ref_heap, r1) && r1->ref == 1 && ref_heap->used == 1,
                        "FREE STRING DECREMENTS REF COUNT");
            ok &= check(ps_string_heap_free_string(ref_heap, r1) && ref_heap->used == 0, "FREE STRING LAST REF");

            ps_string *unknown_ref = ps_string_create("unknown");
            ok &= check(unknown_ref != NULL && !ps_string_heap_free_string(ref_heap, unknown_ref),
                        "FREE UNKNOWN STRING");
            ps_string_free(unknown_ref);
            ok &= check(!ps_string_heap_free_string(NULL, r1), "FREE STRING NULL HEAP");
            ok &= check(!ps_string_heap_free_string(ref_heap, NULL), "FREE STRING NULL VALUE");
        }
    }
    ps_string_heap_free(ref_heap);
    if (!r1_added)
        ps_string_free(r1);
    return ok;
}

static bool test_free_heap(void)
{
    ps_string_heap *heap = ps_string_heap_alloc(2, 1);
    bool ok = check(heap != NULL, "FREE HEAP SETUP");
    if (heap != NULL)
        ok &= check(ps_string_heap_free(heap) == NULL, "FREE");
    return ok;
}

int main(void)
{
    bool ok = true;
    if (!test_alloc())
        ok = false;
    if (!test_grow())
        ok = false;
    if (!test_add_and_create_duplicates())
        ok = false;
    if (!test_add_and_create_grow())
        ok = false;
    if (!test_default_allocation_and_growth())
        ok = false;
    if (!test_create_invalid_inputs())
        ok = false;
    if (!test_add_invalid_inputs())
        ok = false;
    if (!test_dump())
        ok = false;
    if (!test_free_null())
        ok = false;
    if (!test_free_string())
        ok = false;
    if (!test_free_string_reference_count())
        ok = false;
    if (!test_free_heap())
        ok = false;

    printf("TEST STRING HEAP %s\n", ok ? "OK" : "FAILED!");
    return ok ? EXIT_SUCCESS : EXIT_FAILURE;
}
