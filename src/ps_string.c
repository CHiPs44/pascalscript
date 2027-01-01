/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <assert.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "ps_char.h"
#include "ps_memory.h"
#include "ps_string.h"
#include "ps_value.h"

ps_string *ps_string_alloc(ps_string_len max, const ps_char *str)
{
    ps_string *s = (ps_string *)ps_memory_malloc(PS_MEMORY_STRING, sizeof(ps_string) + max * sizeof(ps_char));
    if (s == NULL)
        return NULL; // errno = ENOMEM
    s->ref = 1;
    s->max = max;
    s->len = max;
    // for now, ensure allocated memory is cleared
    memset(s->str, 0, max);
    if (str != NULL)
    {
        memcpy(s->str, str, max * sizeof(ps_char));
    }
    return s;
}

ps_string *ps_string_free(ps_string *s)
{
    if (s != NULL)
        ps_memory_free(PS_MEMORY_STRING, s);

    return NULL;
}

ps_string *ps_string_set(ps_string *s, ps_string_len len, const char *z)
{
    assert(s != NULL);

    if (len > s->max)
    {
        errno = EINVAL; // or E2BUG?
        return NULL;
    }
    s->len = len;
    if (z != NULL)
        memcpy(s->str, z, len);

    return s;
}

ps_string *ps_string_create(const char *z)
{
    size_t len = z == NULL ? 0 : strlen(z); // NOSONAR
    if (len > PS_STRING_MAX_LEN)
    {
        errno = EINVAL;
        return NULL;
    }
    ps_string *s = ps_string_alloc((ps_string_len)len, NULL);
    if (s == NULL)
    {
        errno = ENOMEM;
        return NULL;
    }
    if (ps_string_set(s, (ps_string_len)len, z) == NULL)
    {
        ps_string_free(s);
        errno = EINVAL;
        return NULL;
    }
    return s;
}

ps_string *ps_string_create_char(ps_char c)
{
    ps_string *s = ps_string_alloc(1, NULL);
    if (s == NULL)
        return NULL; // errno = ENOMEM
    s->len = 1;
    s->str[0] = c;
    return s;
}

ps_string *ps_string_concat(const ps_string *a, const ps_string *b)
{
    size_t len = a->len + b->len;
    if (len > PS_STRING_MAX_LEN)
    {
        errno = EINVAL;
        return NULL;
    }
    ps_string *c = ps_string_alloc((ps_string_len)len, NULL);
    if (c == NULL)
    {
        return NULL; // errno = ENOMEM
    }
    memcpy(c->str, a->str, a->len);
    memcpy(c->str + a->len, b->str, b->len);
    c->len = (ps_string_len)len;
    return c;
}

ps_string *ps_string_concat_chars(ps_char a, ps_char b)
{
    ps_string *s = ps_string_alloc(2, NULL);
    if (s == NULL)
        return NULL; // errno = ENOMEM
    s->len = 2;
    s->str[0] = a;
    s->str[1] = b;
    return s;
}

ps_string *ps_string_append_char(ps_string *s, ps_char c)
{
    assert(s != NULL);

    size_t len = s->len + 1;
    if (len > PS_STRING_MAX_LEN)
    {
        errno = EINVAL;
        return NULL;
    }
    ps_string *t = ps_string_alloc((ps_string_len)len, NULL);
    if (t == NULL)
        return NULL; // errno = ENOMEM
    t->len = (ps_string_len)len;
    memcpy(t->str, s->str, s->len * sizeof(ps_char));
    t->str[t->len - 1] = c;
    ps_string_release(s);

    return t;
}

ps_string *ps_string_retain(ps_string *s)
{
    assert(s != NULL);
    if (s->ref != PS_STRING_REF_PERM)
        s->ref += 1;
    return s;
}

ps_string *ps_string_release(ps_string *s)
{
    if (s == NULL)
        return NULL;
    if (s->ref == PS_STRING_REF_PERM)
        return s;
    if (s->ref > 0)
        s->ref -= 1;
    if (s->ref == 0)
        return ps_string_free(s);
    return s;
}

ps_string *ps_string_copy(const ps_string *a, ps_string_len start, ps_string_len length)
{
    if (start < 1 || start > PS_STRING_MAX_LEN)
    {
        errno = EINVAL;
        return NULL;
    }
    // Past end => Empty result, no error
    if (start > a->len)
    {
        ps_string *b = ps_string_alloc(0, NULL);
        if (b == NULL)
            return NULL; // errno = ENOMEM
        return b;
    }
    // Truncate?
    if (start + length > a->len)
        length = a->len - start;
    ps_string *b = ps_string_alloc(length, NULL);
    if (b == NULL)
        return NULL; // errno = ENOMEM
    memcpy(b->str, &a->str[start - 1], length);
    b->len = length;
    return b;
}

int ps_string_compare(const ps_string *a, const ps_string *b)
{
    assert(a != NULL);
    assert(b != NULL);

    size_t min = a->len < b->len ? a->len : b->len;
    int result = memcmp(a->str, b->str, min * sizeof(ps_char));
    // Compare the shared prefix; memcmp returns zero when it matches.
    if (result != 0)
        return result;
    // The shorter string sorts first when one string is a prefix of the other.
    // Equal prefixes compare by length; strings of equal length are equal.
    // (C relational operators such as > produce an int that is exactly 0 when false and 1 when true)
    return (a->len > b->len) - (a->len < b->len);
}

ps_string_len ps_string_position(const ps_string *needle, const ps_string *haystack)
{
    // Empty needle matches at the start (Pascal Pos behavior)
    if (needle->len == 0)
        return 1;
    // Too long needle can't match haystack
    if (needle->len > haystack->len)
        return 0;
    // Loop searching for needle
    size_t last = (size_t)(haystack->len - needle->len);
    size_t needle_bytes = (size_t)needle->len * sizeof(ps_char);
    for (size_t i = 0; i <= last; i++)
    {
        if (memcmp(haystack->str + i, needle->str, needle_bytes) == 0)
            return (ps_string_len)(i + 1); // Pascal positions are 1-based
    }
    // Not found
    return 0;
}

ps_string *ps_string_delete(ps_string *s, ps_string_len index, ps_string_len count)
{
    // Valid index?
    if (index < 1 || index > s->len)
    {
        errno = ERANGE;
        return NULL;
    }
    if (count == 0)
        return ps_string_retain(s);
    // Compute effective count
    ps_string_len available = s->len - index + 1;
    if (count > available)
        count = available;
    // Alloncate result
    ps_string *t = ps_string_alloc(s->len - count, NULL);
    if (t == NULL)
        return NULL; // errno = ENOMEM
    // Copy prefix
    size_t prefix = (size_t)index - 1;
    memcpy(t->str, s->str, prefix * sizeof(t->str[0]));
    // Copy suffix
    size_t suffix_offset = prefix + (size_t)count;
    size_t suffix_len = (size_t)s->len - suffix_offset;
    memcpy(t->str + prefix, s->str + suffix_offset, suffix_len * sizeof(t->str[0]));

    return t;
}

ps_string *ps_string_insert_string(ps_string *source, const ps_string *s, ps_string_len index)
{
    if (source == NULL || s == NULL)
    {
        errno = EINVAL;
        return NULL;
    }
    if (index < 1 || index > source->len + 1)
    {
        errno = EINVAL;
        return NULL;
    }
    // Nothing to insert?
    if (s->len == 0)
        return source;
    // Check if there's enough space
    if (source->len + s->len > source->max)
    {
        errno = EINVAL;
        return NULL;
    }
    // Shift characters to the right to make space
    size_t pos = index - 1;
    memmove(&source->str[pos + s->len], &source->str[pos], source->len - pos);
    // Copy the new string
    memcpy(&source->str[pos], s->str, s->len);
    // Update length
    source->len += s->len;

    return source;
}

ps_string *ps_string_lowercase(const ps_string *s)
{
    ps_string *t = ps_string_alloc(s->max, NULL);
    if (t == NULL)
        return NULL; // errno = ENOMEM

    for (ps_string_len i = 0; i < s->len; i++)
        t->str[i] = ps_char_lowercase(s->str[i]);
    t->len = s->len;
    return t;
}

ps_string *ps_string_uppercase(const ps_string *s)
{
    ps_string *t = ps_string_alloc(s->max, NULL);
    if (t == NULL)
        return NULL; // errno = ENOMEM
    for (ps_string_len i = 0; i < s->len; i++)
        t->str[i] = ps_char_uppercase(s->str[i]);
    t->len = s->len;
    return t;
}

char *ps_string_dump(ps_string *s)
{
    const ps_string_len width = PS_IDENTIFIER_LEN;
    const int format = PS_STRING_MAX_LEN > 255 ? 5 : 3; // NOSONAR
    static char buffer[128];
    if (s == NULL)
        snprintf(buffer, sizeof(buffer), "NULL");
    else
    {
        int display_len = s->len < width ? s->len : width;
        snprintf(buffer, sizeof(buffer), "%0*d/%0*d \"%.*s\"", format, s->len, format, s->max, display_len, s->str);
    }
    return buffer;
}

void ps_string_debug(FILE *f, char *message, ps_string *s)
{
    if (f == NULL)
        f = stderr;
    if (message == NULL || message[0] == 0)
        message = "PS_STRING: ";
    fprintf(f, "DEBUG\t%s%s\n", message, ps_string_dump(s));
}
