/*
    This file is part of the PascalScript Pascal interpreter.
    SPDX-FileCopyrightText: 2024 Christophe "CHiPs" Petit <chips44@gmail.com>
    SPDX-License-Identifier: LGPL-3.0-or-later
*/

#include <string.h>

#include "ps_error.h"
#include "ps_token.h"

void ps_token_debug(FILE *output, const char *message, ps_token *token)
{
    if (output == NULL)
        output = stderr;
    fprintf(output, "%s\t%s\n", message != NULL && *message != '\0' ? message : "TOKEN: ", ps_token_dump_value(token));
}

char *ps_token_type_get_string(ps_token_type token_type, char *default_value)
{
    char *type_name;
    // clang-format off
    switch (token_type) //  NOSONAR (c:S1479 Reduce the number of switch cases from 32 to at most 30.)
    {
        //                                   12345678901234567890
    case PS_TOKEN_NONE:              return "   NONE             ";
    case PS_TOKEN_EOF:               return "   EOF              ";
    case PS_TOKEN_INTEGER_VALUE:     return "   INTEGER          ";
    case PS_TOKEN_UNSIGNED_VALUE:    return "   UNSIGNED         ";
    case PS_TOKEN_REAL_VALUE:        return "   REAL             ";
    case PS_TOKEN_BOOLEAN_VALUE:     return "   BOOLEAN          ";
    case PS_TOKEN_CHAR_VALUE:        return "   CHAR             ";
    case PS_TOKEN_STRING_VALUE:      return "   STRING           ";
    case PS_TOKEN_IDENTIFIER:        return "   IDENTIFIER       ";
    case PS_TOKEN_AT_SIGN:           return "@  AT_SIGN          ";
    case PS_TOKEN_CARET:             return "^  CARET            ";
    case PS_TOKEN_COLON:             return ":  COLON            ";
    case PS_TOKEN_COMMA:             return ",  COMMA            ";
    case PS_TOKEN_DOT:               return ".  DOT              ";
    case PS_TOKEN_EQ:                return "=  EQ               ";
    case PS_TOKEN_GT:                return ">  GT               ";
    case PS_TOKEN_LEFT_BRACKET:      return "[  LEFT_BRACKET     ";
    case PS_TOKEN_LEFT_PARENTHESIS:  return "(  LEFT_PARENTHESIS ";
    case PS_TOKEN_LT:                return "<  LT               ";
    case PS_TOKEN_MINUS:             return "-  MINUS            ";
    case PS_TOKEN_PLUS:              return "+  PLUS             ";
    case PS_TOKEN_RIGHT_BRACKET:     return "]  RIGHT_BRACKET    ";
    case PS_TOKEN_RIGHT_PARENTHESIS: return ")  RIGHT_PARENTHESIS";
    case PS_TOKEN_SEMI_COLON:        return ";  SEMI_COLON       ";
    case PS_TOKEN_SLASH:             return "/  SLASH            ";
    case PS_TOKEN_STAR:              return "*  STAR             ";
    case PS_TOKEN_ASSIGN:            return ":= ASSIGN           ";
    case PS_TOKEN_GE:                return ">= GE               ";
    case PS_TOKEN_LE:                return "<= LE               ";
    case PS_TOKEN_NE:                return "<> NE               ";
    case PS_TOKEN_POWER:             return "** POWER            ";
    case PS_TOKEN_RANGE:             return ".. RANGE            ";
    default:
        type_name = ps_token_get_keyword(token_type);
        if (type_name == NULL)
            return default_value;
        return type_name;
    }
    // clang-format on
}

char *ps_token_dump_value(ps_token *token)
{
    ps_token_type token_type = PS_TOKEN_NONE;
    char *type_name;
    static char buffer[128];
    static char value[80];
    static char string[64];

    type_name = ps_token_type_get_string(token->type, "UNKNOWN");
    memset(value, 0, sizeof(value));
    switch (token->type) // NOSONAR
    {
    case PS_TOKEN_NONE:
        snprintf(value, sizeof(value) - 1, "%04d: %s", token->type, type_name);
        break;
    case PS_TOKEN_EOF:
        snprintf(value, sizeof(value) - 1, "%04d: %s", token->type, type_name);
        break;
    case PS_TOKEN_INTEGER_VALUE:
        snprintf(value, sizeof(value) - 1, "%04d: %" PS_INTEGER_FMT_10, token->type, token->value.i);
        break;
    case PS_TOKEN_UNSIGNED_VALUE:
        snprintf(value, sizeof(value) - 1, "%04d: %" PS_UNSIGNED_FMT_10, token->type, token->value.u);
        break;
    case PS_TOKEN_REAL_VALUE:
        snprintf(value, sizeof(value) - 1, "%04d: %" PS_REAL_FMT, token->type, token->value.r);
        break;
    case PS_TOKEN_BOOLEAN_VALUE:
        snprintf(value, sizeof(value) - 1, "%04d: '%s'", token->type, token->value.b ? "TRUE" : "FALSE");
        break;
    case PS_TOKEN_CHAR_VALUE:
        snprintf(value, sizeof(value) - 1, "%04d: '%c'", token->type, token->value.c);
        break;
    case PS_TOKEN_STRING_VALUE:
        memset(string, 0, sizeof(string));
        size_t len = token->value.s.len > sizeof(string) - 1 ? sizeof(string) - 1 : token->value.s.len;
        memcpy(string, token->value.s.str, len);
        string[len] = '\0';
        snprintf(value, sizeof(value) - 1, "%04d: '%s'", token->type, string);
        break;
    case PS_TOKEN_IDENTIFIER:
        snprintf(value, sizeof(value) - 1, "%04d: '%s'", token->type, token->value.identifier);
        break;
    /* These are now handled as keywords, see below */
    case PS_TOKEN_AT_SIGN:           // "@"
    case PS_TOKEN_CARET:             // "^"
    case PS_TOKEN_COLON:             // ":"
    case PS_TOKEN_COMMA:             // ","
    case PS_TOKEN_DOT:               // "."
    case PS_TOKEN_EQ:                // "="
    case PS_TOKEN_GT:                // ">"
    case PS_TOKEN_LEFT_BRACKET:      // "["
    case PS_TOKEN_LEFT_PARENTHESIS:  // "("
    case PS_TOKEN_LT:                // "<"
    case PS_TOKEN_MINUS:             // "-"
    case PS_TOKEN_PLUS:              // "+"
    case PS_TOKEN_RIGHT_BRACKET:     // "]"
    case PS_TOKEN_RIGHT_PARENTHESIS: // ")"
    case PS_TOKEN_SEMI_COLON:        // ";"
    case PS_TOKEN_SLASH:             // "/"
    case PS_TOKEN_STAR:              // "*"
    case PS_TOKEN_ASSIGN:            // ":="
    case PS_TOKEN_GE:                // ">="
    case PS_TOKEN_LE:                // "<="
    case PS_TOKEN_NE:                // "<>"
    case PS_TOKEN_POWER:             // "**"
    case PS_TOKEN_RANGE:             // ".."
        type_name = "KEYWORD";
        snprintf(value, sizeof(value) - 1, "%04d: '%s'", token->type, token->value.identifier);
        break;
    default:
        if (type_name)
            token_type = ps_token_is_keyword(token->value.identifier);
        if (token_type == PS_TOKEN_IDENTIFIER)
        {
            type_name = "UNKNOWN";
            snprintf(value, sizeof(value) - 1, "'%s'", "?");
        }
        else
        {
            type_name = "KEYWORD";
            snprintf(value, sizeof(value) - 1, "%04d: '%s'", token->type, token->value.identifier);
        }
        break;
    }
    snprintf(buffer, sizeof(buffer) - 1, "type=%-16s, value=%s", type_name, value);
    return buffer;
}

typedef struct s_ps_keyword
{
    char *keyword;
    ps_token_type token_type;
    bool is_symbol;
} ps_keyword;

/** @brief PascalScript reserved keywords */
/** @note *MUST* be sorted in alphabetical order for dichotomic search below to work */
const ps_keyword keywords[] = {
        // clang-format off
    { .keyword = "-"                , .token_type = PS_TOKEN_MINUS            , .is_symbol = true  },
    { .keyword = ","                , .token_type = PS_TOKEN_COMMA            , .is_symbol = true  },
    { .keyword = ";"                , .token_type = PS_TOKEN_SEMI_COLON       , .is_symbol = true  },
    { .keyword = ":"                , .token_type = PS_TOKEN_COLON            , .is_symbol = true  },
    { .keyword = ":="               , .token_type = PS_TOKEN_ASSIGN           , .is_symbol = true  },
    { .keyword = ".."               , .token_type = PS_TOKEN_RANGE            , .is_symbol = true  },
    { .keyword = "."                , .token_type = PS_TOKEN_DOT              , .is_symbol = true  },
    { .keyword = "("                , .token_type = PS_TOKEN_LEFT_PARENTHESIS , .is_symbol = true  },
    { .keyword = ")"                , .token_type = PS_TOKEN_RIGHT_PARENTHESIS, .is_symbol = true  },
    { .keyword = "["                , .token_type = PS_TOKEN_LEFT_BRACKET     , .is_symbol = true  },
    { .keyword = "]"                , .token_type = PS_TOKEN_RIGHT_BRACKET    , .is_symbol = true  },
    { .keyword = "@"                , .token_type = PS_TOKEN_AT_SIGN          , .is_symbol = true  },
    { .keyword = "*"                , .token_type = PS_TOKEN_STAR             , .is_symbol = true  },
    { .keyword = "**"               , .token_type = PS_TOKEN_POWER            , .is_symbol = true  },
    { .keyword = "/"                , .token_type = PS_TOKEN_SLASH            , .is_symbol = true  },
    { .keyword = "^"                , .token_type = PS_TOKEN_CARET            , .is_symbol = true  },
    { .keyword = "+"                , .token_type = PS_TOKEN_PLUS             , .is_symbol = true  },
    { .keyword = "<"                , .token_type = PS_TOKEN_LT               , .is_symbol = true  },
    { .keyword = "<="               , .token_type = PS_TOKEN_LE               , .is_symbol = true  },
    { .keyword = "<>"               , .token_type = PS_TOKEN_NE               , .is_symbol = true  },
    { .keyword = "="                , .token_type = PS_TOKEN_EQ               , .is_symbol = true  },
    { .keyword = ">"                , .token_type = PS_TOKEN_GT               , .is_symbol = true  },
    { .keyword = ">="               , .token_type = PS_TOKEN_GE               , .is_symbol = true  },
    { .keyword = "AND"              , .token_type = PS_TOKEN_AND              , .is_symbol = false },
    { .keyword = "ARRAY"            , .token_type = PS_TOKEN_ARRAY            , .is_symbol = false },
    { .keyword = "BEGIN"            , .token_type = PS_TOKEN_BEGIN            , .is_symbol = false },
    { .keyword = "BOOLEAN"          , .token_type = PS_TOKEN_BOOLEAN          , .is_symbol = false },
    { .keyword = "CASE"             , .token_type = PS_TOKEN_CASE             , .is_symbol = false },
    { .keyword = "CHAR"             , .token_type = PS_TOKEN_CHAR             , .is_symbol = false },
    { .keyword = "CONST"            , .token_type = PS_TOKEN_CONST            , .is_symbol = false },
    { .keyword = "DIV"              , .token_type = PS_TOKEN_DIV              , .is_symbol = false },
    { .keyword = "DO"               , .token_type = PS_TOKEN_DO               , .is_symbol = false },
    { .keyword = "DOWNTO"           , .token_type = PS_TOKEN_DOWNTO           , .is_symbol = false },
    { .keyword = "ELSE"             , .token_type = PS_TOKEN_ELSE             , .is_symbol = false },
    { .keyword = "END"              , .token_type = PS_TOKEN_END              , .is_symbol = false },
    { .keyword = "FILE"             , .token_type = PS_TOKEN_FILE             , .is_symbol = false },
    { .keyword = "FOR"              , .token_type = PS_TOKEN_FOR              , .is_symbol = false },
    { .keyword = "FUNCTION"         , .token_type = PS_TOKEN_FUNCTION         , .is_symbol = false },
    { .keyword = "GOTO"             , .token_type = PS_TOKEN_GOTO             , .is_symbol = false },
    { .keyword = "IF"               , .token_type = PS_TOKEN_IF               , .is_symbol = false },
    { .keyword = "IMPLEMENTATION"   , .token_type = PS_TOKEN_IMPLEMENTATION   , .is_symbol = false },
    { .keyword = "IN"               , .token_type = PS_TOKEN_IN               , .is_symbol = false },
    { .keyword = "INTEGER"          , .token_type = PS_TOKEN_INTEGER          , .is_symbol = false },
    { .keyword = "INTERFACE"        , .token_type = PS_TOKEN_INTERFACE        , .is_symbol = false },
    { .keyword = "LABEL"            , .token_type = PS_TOKEN_LABEL            , .is_symbol = false },
    { .keyword = "MOD"              , .token_type = PS_TOKEN_MOD              , .is_symbol = false },
    { .keyword = "NIL"              , .token_type = PS_TOKEN_NIL              , .is_symbol = false },
    { .keyword = "NOT"              , .token_type = PS_TOKEN_NOT              , .is_symbol = false },
    { .keyword = "OF"               , .token_type = PS_TOKEN_OF               , .is_symbol = false },
    { .keyword = "OR"               , .token_type = PS_TOKEN_OR               , .is_symbol = false },
    { .keyword = "OTHERWISE"        , .token_type = PS_TOKEN_OTHERWISE        , .is_symbol = false },
    { .keyword = "OUT"              , .token_type = PS_TOKEN_OUT              , .is_symbol = false },
    { .keyword = "PROCEDURE"        , .token_type = PS_TOKEN_PROCEDURE        , .is_symbol = false },
    { .keyword = "PROGRAM"          , .token_type = PS_TOKEN_PROGRAM          , .is_symbol = false },
    { .keyword = "REAL"             , .token_type = PS_TOKEN_REAL             , .is_symbol = false },
    { .keyword = "RECORD"           , .token_type = PS_TOKEN_RECORD           , .is_symbol = false },
    { .keyword = "REPEAT"           , .token_type = PS_TOKEN_REPEAT           , .is_symbol = false },
    { .keyword = "SET"              , .token_type = PS_TOKEN_SET              , .is_symbol = false },
    { .keyword = "SHL"              , .token_type = PS_TOKEN_SHL              , .is_symbol = false },
    { .keyword = "SHR"              , .token_type = PS_TOKEN_SHR              , .is_symbol = false },
    { .keyword = "STRING"           , .token_type = PS_TOKEN_STRING           , .is_symbol = false },
    { .keyword = "TEXT"             , .token_type = PS_TOKEN_TEXT             , .is_symbol = false },
    { .keyword = "THEN"             , .token_type = PS_TOKEN_THEN             , .is_symbol = false },
    { .keyword = "TO"               , .token_type = PS_TOKEN_TO               , .is_symbol = false },
    { .keyword = "TYPE"             , .token_type = PS_TOKEN_TYPE             , .is_symbol = false },
    { .keyword = "UNIT"             , .token_type = PS_TOKEN_UNIT             , .is_symbol = false },
    { .keyword = "UNSIGNED"         , .token_type = PS_TOKEN_UNSIGNED         , .is_symbol = false },
    { .keyword = "UNTIL"            , .token_type = PS_TOKEN_UNTIL            , .is_symbol = false },
    { .keyword = "USES"             , .token_type = PS_TOKEN_USES             , .is_symbol = false },
    { .keyword = "VAR"              , .token_type = PS_TOKEN_VAR              , .is_symbol = false },
    { .keyword = "WHILE"            , .token_type = PS_TOKEN_WHILE            , .is_symbol = false },
    { .keyword = "WITH"             , .token_type = PS_TOKEN_WITH             , .is_symbol = false },
    { .keyword = "XOR"              , .token_type = PS_TOKEN_XOR              , .is_symbol = false },
        // clang-format on
};
#define PS_KEYWORDS_COUNT (sizeof(keywords) / sizeof(struct s_ps_keyword))

char *ps_token_get_keyword(ps_token_type token_type)
{
    for (size_t i = 0; i < PS_KEYWORDS_COUNT; i++)
    {
        if (keywords[i].token_type == token_type)
            return keywords[i].keyword;
    }
    return NULL;
}

ps_token_type ps_token_is_keyword(const ps_char *identifier)
{
    // NB: identifier must already be normalized to uppercase
    int left = 0;
    int right = PS_KEYWORDS_COUNT - 1;
    int mid;
    int cmp;
    while (left <= right)
    {
        mid = left + (right - left) / 2;
        cmp = strcmp((const char *)identifier, keywords[mid].keyword);
        if (cmp == 0)
            return keywords[mid].token_type;
        else if (cmp < 0)
            right = mid - 1;
        else
            left = mid + 1;
    }
    return PS_TOKEN_IDENTIFIER;
}
