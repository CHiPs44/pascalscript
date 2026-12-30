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
    heap->data = (ps_string **)ps_memory_calloc(PS_MEMORY_STRING, heap->size, sizeof(ps_string *));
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
            if (heap->data[i] != NULL)
                heap->data[i] = ps_string_free(heap->data[i]);
        ps_memory_free(PS_MEMORY_STRING, heap->data);
    }
    ps_memory_free(PS_MEMORY_STRING, heap);

    return NULL;
}

static unsigned int ps_string_heap_get_hash_key(const ps_string *string)
{
    // DJB2, cf. https://en.wikipedia.org/wiki/Universal_hashing#Hashing_strings
    // 33 * x => 32 * x + x => x << 5 + x
    if (string == NULL)
        return 0;
    unsigned int hash = 5381u;
    for (ps_string_len i = 0; i < string->len; i++)
    {
        unsigned int c = (unsigned char)string->str[i];
        hash = (hash << 5) + hash + c;
    }
    return hash;
}

static bool ps_string_heap_strings_equal(const ps_string *a, const ps_string *b)
{
    return a == b || (a->len == b->len && memcmp(a->str, b->str, a->len * sizeof(a->str[0])) == 0);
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
    unsigned int hash = ps_string_heap_get_hash_key(s);
    size_t index = hash % heap->size;
    size_t start = index;
    // Loop until we find the string or looped back to the start
    do
    {
        if (heap->data[index] == NULL)
            return SIZE_MAX; // empty slot: insertion stops at the first NULL
        if (ps_string_heap_strings_equal(heap->data[index], s))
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

    unsigned int hash = ps_string_heap_get_hash_key(s);
    size_t index = hash % heap->size;
    if (debug)
        fprintf(stderr, "s='%.*s' h=%u i=%zu sz=%zu\n", (int)s->len, s->str, hash, index, heap->size);
    size_t start = index;
    // Loop until we find an empty slot or looped back to the start
    do
    {
        if (heap->data[index] == NULL)
        {
            heap->data[index] = s;
            heap->data[index]->ref = 1;
            heap->used++;
            if (debug)
                fprintf(stderr, "ps_string_heap_create: created string '%.*s' at index %zu\n", (int)s->len, s->str,
                        index);
            return index;
        }
        if (ps_string_heap_strings_equal(heap->data[index], s))
        {
            heap->data[index]->ref += 1;
            if (debug)
                fprintf(stderr, "ps_string_heap_create: found string '%.*s' at index %zu, ref_count=%d\n",
                        (int)heap->data[index]->len, heap->data[index]->str, index, heap->data[index]->ref);
            if (heap->data[index] != s)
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
    ps_string **new_data = (ps_string **)ps_memory_calloc(PS_MEMORY_STRING, new_size, sizeof(ps_string *));
    if (new_data == NULL)
        return false;
    for (size_t i = 0; i < old_size; i++)
    {
        if (heap->data[i] == NULL)
            continue;
        size_t index = ps_string_heap_get_hash_key(heap->data[i]) % new_size;
        while (new_data[index] != NULL)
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
    return index == SIZE_MAX ? NULL : heap->data[index];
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

bool ps_string_heap_free_string(ps_string_heap *heap, ps_string *s)
{
    size_t index = ps_string_heap_find(heap, s);
    if (index == SIZE_MAX)
        return false; // String not found in the heap
    if (heap->data[index]->ref > 1)
    {
        // Other references exist: just decrement
        heap->data[index]->ref -= 1;
        return true;
    }
    if (ps_string_heap_debug)
        fprintf(stderr, "HEAP FREE STRING: %.*s %u/%u\n", (int)s->len, s->str, s->len, s->max);
    heap->data[index] = ps_string_free(heap->data[index]);
    heap->used -= 1;
    return true;
}

ps_string_heap *ps_string_heap_alloc(size_t size, size_t more);

void ps_string_heap_dump(FILE *f, const ps_string_heap *heap)
{
    if (f == NULL)
        f = stderr;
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
            ps_string *string = heap->data[i];
            if (string != NULL)
            {
                used += 1;
                fprintf(f, "  %08zu %08d ", i, string->ref);
                fwrite(string->str, sizeof(string->str[0]), string->len, f);
                fprintf(f, " max=%03u len=%03u\n", string->max, string->len);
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
