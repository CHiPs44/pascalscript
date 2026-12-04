/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2025 Christophe 'CHiPs' Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <errno.h>
#include <stdio.h>
#include <string.h>

#include "ps_memory.h"
#include "ps_string_heap.h"
#include "ps_tools.h"

bool ps_string_heap_debug = false;

ps_string_heap *ps_string_heap_alloc(size_t size, size_t more)
{
    ps_string_heap *heap = (ps_string_heap *)ps_memory_malloc(PS_MEMORY_STRING, sizeof(ps_string_heap));
    if (heap == NULL)
        return NULL; // errno = ENOMEM
    heap->size = size > 0 ? size : PS_STRING_HEAP_SIZE;
    heap->more = more > 0 ? more : heap->size;
    heap->used = 0;
    heap->data = (ps_string_heap_entry *)ps_memory_calloc(PS_MEMORY_STRING, heap->size, sizeof(ps_string_heap_entry));
    if (heap->data == NULL)
    {
        ps_memory_free(PS_MEMORY_STRING, heap);
        return NULL; // errno = ENOMEM
    }
    return heap;
}

ps_string_heap *ps_string_heap_free(ps_string_heap *heap)
{
    if (heap == NULL)
        return NULL;
    if (heap->data != NULL)
    {
        if (ps_string_heap_debug)
            ps_string_heap_dump(stderr, heap);
        for (size_t i = 0; i < heap->size; i++)
            if (heap->data[i].string != NULL)
                heap->data[i].string = ps_string_free(heap->data[i].string);
        ps_memory_free(PS_MEMORY_STRING, heap->data);
    }
    ps_memory_free(PS_MEMORY_STRING, heap);

    return NULL;
}

static unsigned int ps_string_heap_get_hash_key(const char *z)
{
    // DJB2, cf. https://en.wikipedia.org/wiki/Universal_hashing#Hashing_strings
    // 33 * x => 32 * x + x => x << 5 + x
    if (z == NULL)
        return 0;
    unsigned int hash = 5381u;
    unsigned int c = (unsigned int)(*z);
    while (c)
    {
        hash = (hash << 5) + hash + c;
        z++;
        c = (unsigned int)(*z);
    }
    return hash;
}

/**
 * @brief Find the heap entry holding this string (searched by content)
 * @return index of the entry, or SIZE_MAX if not found
 * @note relies on linear probing without tombstones: an empty slot ends the chain
 */
static size_t ps_string_heap_find(const ps_string_heap *heap, const ps_string *s)
{
    if (heap == NULL || s == NULL)
        return SIZE_MAX;
    unsigned int hash = ps_string_heap_get_hash_key((const char *)s->str);
    size_t index = hash % heap->size;
    size_t start = index;
    // Loop until we find the string or looped back to the start
    do
    {
        if (heap->data[index].string == NULL)
            return SIZE_MAX; // empty slot: insertion stops at the first NULL
        if (heap->data[index].string == s || strcmp((char *)(heap->data[index].string->str), (char *)s->str) == 0)
            return index;
        index = (index + 1) % heap->size;
    } while (index != start);
    return SIZE_MAX;
}

/**
 * @brief Add string to heap or increment ref_count
 * @return Index of string in heap or SIZE_MAX on error
 */
static size_t ps_string_heap_add_internal(ps_string_heap *heap, ps_string *s)
{
    bool debug = false;

    if (s == NULL || heap == NULL)
    {
        errno = EINVAL;
        return SIZE_MAX;
    }
    if (heap->used >= heap->size && !ps_string_heap_grow(heap))
    {
        errno = EOVERFLOW;
        return SIZE_MAX;
    }

    unsigned int hash = ps_string_heap_get_hash_key((const char *)s->str);
    size_t index = hash % heap->size;
    if (debug)
        fprintf(stderr, "s='%s' h=%d i=%zu sz=%zu\n", s->str, hash, index, heap->size);
    size_t start = index;
    // Loop until we find an empty slot or looped back to the start
    do
    {
        if (heap->data[index].string == NULL)
        {
            heap->data[index].string = s;
            heap->data[index].ref_count = 1;
            heap->used++;
            if (debug)
                fprintf(stderr, "ps_string_heap_create: created string '%s' at index %zu\n", (char *)s->str, index);
            return index;
        }
        if (heap->data[index].string == s || strcmp((char *)(heap->data[index].string->str), (char *)s->str) == 0)
        {
            heap->data[index].ref_count += 1;
            if (debug)
                fprintf(stderr, "ps_string_heap_create: found string '%s' at index %zu, ref_count=%d\n",
                        (char *)heap->data[index].string->str, index, heap->data[index].ref_count);
            if (heap->data[index].string != s)
                ps_string_free(s);
            return index;
        }
        index = (index + 1) % heap->size;
    } while (index != start);

    return SIZE_MAX;
}

bool ps_string_heap_grow(ps_string_heap *heap)
{
    if (heap == NULL || heap->more == 0)
        return false;
    size_t old_size = heap->size;
    size_t new_size = heap->size + heap->more;
    if (new_size <= old_size)
        return false;
    ps_string_heap_entry *new_data =
            (ps_string_heap_entry *)ps_memory_calloc(PS_MEMORY_STRING, new_size, sizeof(ps_string_heap_entry));
    if (new_data == NULL)
        return false;
    for (size_t i = 0; i < old_size; i++)
    {
        if (heap->data[i].string == NULL)
            continue;
        size_t index = ps_string_heap_get_hash_key((const char *)heap->data[i].string->str) % new_size;
        while (new_data[index].string != NULL)
            index = (index + 1) % new_size;
        new_data[index] = heap->data[i];
    }
    ps_memory_free(PS_MEMORY_STRING, heap->data);
    heap->data = new_data;
    heap->size = new_size;
    return true;
}

ps_string *ps_string_heap_add(ps_string_heap *heap, ps_string *s)
{
    size_t index = ps_string_heap_add_internal(heap, s);
    return index == SIZE_MAX ? NULL : heap->data[index].string;
}

ps_string *ps_string_heap_create(ps_string_heap *heap, const char *z)
{
    if (heap == NULL || z == NULL)
    {
        errno = EINVAL;
        return NULL;
    }
    ps_string *s = ps_string_create(z);
    if (s == NULL)
        return NULL;
    ps_string *result = ps_string_heap_add(heap, s);
    if (result == NULL)
        ps_string_free(s);
    return result;
}

ps_string *ps_string_heap_retain(ps_string_heap *heap, const ps_string *s)
{
    if (heap == NULL || s == NULL)
    {
        errno = EINVAL;
        return NULL;
    }
    size_t index = ps_string_heap_find(heap, s);
    if (index == SIZE_MAX)
    {
        // Not interned yet: add a copy of the content, the caller keeps owning s
        ps_string *copy = ps_string_create((const char *)s->str);
        if (copy == NULL)
            return NULL;
        index = ps_string_heap_add_internal(heap, copy); // takes ownership of copy
        if (index == SIZE_MAX)
        {
            ps_string_free(copy);
            return NULL;
        }
    }
    else
        heap->data[index].ref_count += 1;
    if (ps_string_heap_debug)
        fprintf(stderr, "HEAP RETAIN: '%s' ref_count=%u\n", (char *)heap->data[index].string->str,
                (unsigned int)heap->data[index].ref_count);
    return heap->data[index].string;
}

ps_string *ps_string_heap_release(ps_string_heap *heap, const ps_string *s)
{
    if (heap == NULL || s == NULL)
        return NULL; // idempotent, matches ps_string_free(NULL) behavior
    size_t index = ps_string_heap_find(heap, s);
    if (index == SIZE_MAX)
        return NULL; // not owned by this heap: nothing to do
    if (heap->data[index].ref_count > 1)
    {
        heap->data[index].ref_count -= 1;
        if (ps_string_heap_debug)
            fprintf(stderr, "HEAP RELEASE: '%s' ref_count=%u\n", (char *)s->str,
                    (unsigned int)heap->data[index].ref_count);
        return heap->data[index].string;
    }
    // last reference: free the string and its entry
    if (ps_string_heap_debug)
        fprintf(stderr, "HEAP RELEASE FREE: '%s'\n", (char *)s->str);
    heap->data[index].string = ps_string_free(heap->data[index].string);
    heap->data[index].ref_count = 0;
    heap->used -= 1;
    return NULL;
}

bool ps_string_heap_free_string(ps_string_heap *heap, ps_string *s)
{
    size_t index = ps_string_heap_find(heap, s);
    if (index == SIZE_MAX)
        return false; // String not found in the heap
    if (heap->data[index].ref_count > 1)
    {
        // Other references exist: just decrement
        heap->data[index].ref_count -= 1;
        return true;
    }
    if (ps_string_heap_debug)
        fprintf(stderr, "HEAP FREE STRING: %s %u/%u\n", (char *)s->str, s->len, s->max);
    heap->data[index].string = ps_string_free(heap->data[index].string);
    heap->data[index].ref_count = 0;
    heap->used -= 1;
    return true;
}

ps_string_heap *ps_string_heap_alloc(size_t size, size_t more);

void ps_string_heap_dump(FILE *f, const ps_string_heap *heap)
{
    f = f == NULL ? stderr : f;
    if (heap == NULL)
    {
        fprintf(f, "String Heap: (null)\n");
        return;
    }
    size_t free = 0;
    size_t used = 0;
    fprintf(f, "String Heap: size=%zu, used=%zu, more=%zu\n", heap->size, heap->used, heap->more);
    if (heap->data != NULL)
    {
        for (size_t i = 0; i < heap->size; i++)
        {
            if (heap->data[i].string != NULL)
            {
                used += 1;
                fprintf(f, "  %08zu %08d %-100s max=%03u len=%03u\n", i, heap->data[i].ref_count,
                        (char *)heap->data[i].string->str, heap->data[i].string->max, heap->data[i].string->len);
            }
            else
            {
                free += 1;
            }
        }
    }
    fprintf(f, "  Free slots: %s, Used slots: %s\n", free == heap->size - heap->used ? "OK" : "KO",
            used == heap->used ? "OK" : "KO");
}
