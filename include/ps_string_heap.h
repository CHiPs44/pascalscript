/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#ifndef _PS_STRING_HEAP_H
#define _PS_STRING_HEAP_H

#include <stdio.h>

#include "ps_string.h"

#ifdef __cplusplus
extern "C"
{
#endif

#ifndef PS_STRING_HEAP_SIZE
#define PS_STRING_HEAP_SIZE (32)
#endif

#ifndef PS_STRING_HEAP_MORE
#define PS_STRING_HEAP_MORE (32)
#endif

    /**
     * @brief String heap to make string constants unique instead of duplicating them.
     */
    typedef struct s_ps_string_heap
    {
        size_t size;      /** @brief allocated count                   */
        size_t used;      /** @brief currently used count              */
        size_t more;      /** @brief amount added for each grow        */
        ps_string **data; /** @brief the strings with reference counts */
    } ps_string_heap;

#define PS_STRING_HEAP_SIZEOF sizeof(ps_string_heap)

    /**
     * @brief Allocate a string heap.
     * @param size Initial number of string slots.
     * @param more Number of slots to add when the heap grows.
     * @return The allocated heap, or NULL on allocation failure.
     */
    ps_string_heap *ps_string_heap_alloc(size_t size, size_t more);

    /**
     * @brief Free a string heap and its contents.
     * @param heap Heap to free; may be NULL.
     * @return NULL.
     */
    ps_string_heap *ps_string_heap_free(ps_string_heap *heap);

    /**
     * @brief Add a string to the heap, reusing an existing equal string when possible.
     * @param heap Heap to add the string to.
     * @param s String to add.
     * @return The string stored in the heap, or NULL on failure.
     */
    ps_string *ps_string_heap_add(ps_string_heap *heap, ps_string *s);

    /**
     * @brief Create a string and add it to the heap.
     * @param heap Heap to add the string to.
     * @param z Null-terminated string to create.
     * @return The string stored in the heap, or NULL on failure.
     */
    ps_string *ps_string_heap_create(ps_string_heap *heap, const char *z);

    /**
     * @brief Increase the heap's capacity.
     * @param heap Heap to grow.
     * @return true on success, false on failure.
     */
    bool ps_string_heap_grow(ps_string_heap *heap);

    /**
     * @brief Remove a string from the heap.
     * @param heap Heap containing the string.
     * @param s String to remove.
     * @return true if the string was removed, false otherwise.
     */
    bool ps_string_heap_free_string(ps_string_heap *heap, ps_string *s);

    /**
     * @brief Write a description of the heap to a stream.
     * @param f Stream to write to.
     * @param heap Heap to describe.
     */
    void ps_string_heap_dump(FILE *f, const ps_string_heap *heap);

#ifdef __cplusplus
}
#endif

#endif /* _PS_STRING_HEAP_H */
