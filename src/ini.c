/* inih -- simple .INI file parser

SPDX-License-Identifier: BSD-3-Clause

Copyright (C) 2009-2025, Ben Hoyt

inih is released under the New BSD license (see LICENSE.txt). Go to the project
home page for more info:

https://github.com/benhoyt/inih

*/

/* nvtop: this is inih r63, formatted with clang-format and changed for nvtop.
   Every change is marked with an "nvtop" comment, here and in ini.h, to port
   them to a newer inih:
   - an overlong line is never passed cut short to the handler, and the
     parsing goes on with the next line; an overlong comment is skipped;
   - ini_parse_file_notify_sections() tells the handler where each section
     starts and which of its lines are rejected, and gives the keys after a
     section header without ']' to an unnamed section;
   - INI_ALLOW_MULTILINE is off and INI_MAX_LINE is 512 in ini.h. */

#if defined(_MSC_VER) && !defined(_CRT_SECURE_NO_WARNINGS)
#define _CRT_SECURE_NO_WARNINGS
#endif

#include <assert.h>
#include <ctype.h>
#include <stdio.h>
#include <string.h>

#include "ini.h"

#if !INI_USE_STACK
#if INI_CUSTOM_ALLOCATOR
#include <stddef.h>
void *ini_malloc(size_t size);
void ini_free(void *ptr);
void *ini_realloc(void *ptr, size_t size);
#else
#include <stdlib.h>
#define ini_malloc malloc
#define ini_free free
#define ini_realloc realloc
#endif
#endif

/* Used by ini_parse_string() to keep track of string parsing state. */
typedef struct {
  const char *ptr;
  size_t num_left;
} ini_parse_string_ctx;

/* Strip whitespace chars off end of given string, in place. end must be a
   pointer to the NUL terminator at the end of the string. Return s. */
static char *ini_rstrip(char *s, char *end) {
  while (end > s && isspace((unsigned char)(*--end)))
    *end = '\0';
  return s;
}

/* Return pointer to first non-whitespace char in given string. */
static char *ini_lskip(const char *s) {
  while (*s && isspace((unsigned char)(*s)))
    s++;
  return (char *)s;
}

/* Return pointer to first char (of chars) or inline comment in given string,
   or pointer to NUL at end of string if neither found. Inline comment must
   be prefixed by a whitespace character to register as a comment. */
static char *ini_find_chars_or_comment(const char *s, const char *chars) {
#if INI_ALLOW_INLINE_COMMENTS
  int was_space = 0;
  while (*s && (!chars || !strchr(chars, *s)) && !(was_space && strchr(INI_INLINE_COMMENT_PREFIXES, *s))) {
    was_space = isspace((unsigned char)(*s));
    s++;
  }
#else
  while (*s && (!chars || !strchr(chars, *s))) {
    s++;
  }
#endif
  return (char *)s;
}

/* Similar to strncpy, but ensures dest (size bytes) is
   NUL-terminated, and doesn't pad with NULs. */
static char *ini_strncpy0(char *dest, const char *src, size_t size) {
  /* Could use strncpy internally, but it causes gcc warnings (see issue #91) */
  size_t i;
  for (i = 0; i < size - 1 && src[i]; i++)
    dest[i] = src[i];
  dest[i] = '\0';
  return dest;
}

/* nvtop: read a chunk of a line to discard. The reader keeps NUL bytes, which hide
   the end of the chunk from strlen(): fill the buffer with spaces first, so a
   newline anywhere in it was read. Return false at the end of the stream. */
static int ini_read_chunk(ini_reader reader, char *chunk, size_t size, void *stream) {
  memset(chunk, ' ', size);
  return reader(chunk, (int)size, stream) != NULL;
}

/* nvtop: ini_parse_stream() with notify_sections for
   ini_parse_file_notify_sections() */
static int ini_parse_stream_impl(ini_reader reader, void *stream, ini_handler handler, void *user,
                                 int notify_sections) {
  /* Uses a fair bit of stack (use heap instead if you need to) */
#if INI_USE_STACK
  char line[INI_MAX_LINE];
  size_t max_line = INI_MAX_LINE;
#else
  char *line;
  size_t max_line = INI_INITIAL_ALLOC;
#endif
#if INI_ALLOW_REALLOC && !INI_USE_STACK
  char *new_line;
#endif
  char section[INI_MAX_SECTION] = "";
#if INI_ALLOW_MULTILINE
  char prev_name[INI_MAX_NAME] = "";
#endif

  size_t offset;
  char *start;
  char *end;
  char *name;
  char *value;
  int lineno = 0;
  int error = 0;
  char abyss[16]; /* Used to consume input when a line is too long. */

  assert(reader != NULL);
  assert(stream != NULL);
  assert(handler != NULL);

#if !INI_USE_STACK
  line = (char *)ini_malloc(INI_INITIAL_ALLOC);
  if (!line) {
    return -2;
  }
#endif

#if INI_HANDLER_LINENO
#define HANDLER(u, s, n, v) handler(u, s, n, v, lineno)
#else
#define HANDLER(u, s, n, v) handler(u, s, n, v)
#endif

  /* Scan through stream line by line */
  while (reader(line, (int)max_line, stream) != NULL) {
    offset = strlen(line);

#if INI_ALLOW_REALLOC && !INI_USE_STACK
    while (max_line < INI_MAX_LINE && offset == max_line - 1 && line[offset - 1] != '\n') {
      max_line *= 2;
      if (max_line > INI_MAX_LINE)
        max_line = INI_MAX_LINE;
      new_line = ini_realloc(line, max_line);
      if (!new_line) {
        ini_free(line);
        return -2;
      }
      line = new_line;
      if (reader(line + offset, (int)(max_line - offset), stream) == NULL)
        break;
      offset += strlen(line + offset);
    }
#endif

    lineno++;

    start = line;
#if INI_ALLOW_BOM
    if (lineno == 1 && (unsigned char)start[0] == 0xEF && (unsigned char)start[1] == 0xBB &&
        (unsigned char)start[2] == 0xBF) {
      start += 3;
    }
#endif

    /* nvtop: moved after the BOM is skipped, and rewritten.
       If line exceeded INI_MAX_LINE bytes, discard till end of line. Never pass
       the truncated line to the handler, so no value is set cut short, and keep
       parsing the next lines. A full buffer without a newline is complete when
       the stream ends or only the line ending follows. A start-of-line comment
       is whole from its start, so an overlong one is not an error. Blanks filling
       the buffer could hide a key, which is rejected. */
    if (offset == max_line - 1 && line[offset - 1] != '\n' && ini_read_chunk(reader, abyss, sizeof(abyss), stream) &&
        strcmp(abyss, "\n") != 0 && strcmp(abyss, "\r\n") != 0) {
      char *first = ini_lskip(start);
      /* strchr() also matches the NUL of a buffer of only blanks */
      if (*first && strchr(INI_START_COMMENT_PREFIXES, *first)) {
        while (!memchr(abyss, '\n', sizeof(abyss)) && ini_read_chunk(reader, abyss, sizeof(abyss), stream))
          ;
        continue;
      }
      if (!error)
        error = lineno;
      while (!memchr(abyss, '\n', sizeof(abyss)) && ini_read_chunk(reader, abyss, sizeof(abyss), stream))
        ;
      if (notify_sections) /* nvtop */
        HANDLER(user, section, NULL, "");
#if INI_ALLOW_MULTILINE
      prev_name[0] = '\0';
#endif
#if INI_STOP_ON_FIRST_ERROR
      break;
#endif
      continue;
    }

    start = ini_rstrip(ini_lskip(start), line + offset);

    if (strchr(INI_START_COMMENT_PREFIXES, *start)) {
      /* Start-of-line comment */
    }
#if INI_ALLOW_MULTILINE
    else if (*prev_name && *start && start > line) {
#if INI_ALLOW_INLINE_COMMENTS
      end = ini_find_chars_or_comment(start, NULL);
      *end = '\0';
      ini_rstrip(start, end);
#endif
      /* Non-blank line with leading whitespace, treat as continuation
         of previous name's value (as per Python configparser). */
      if (!HANDLER(user, section, prev_name, start) && !error)
        error = lineno;
    }
#endif
    else if (*start == '[') {
      /* A "[section]" line */
      end = ini_find_chars_or_comment(start + 1, "]");
      if (*end == ']') {
        *end = '\0';
        ini_strncpy0(section, start + 1, sizeof(section));
#if INI_ALLOW_MULTILINE
        *prev_name = '\0';
#endif
        /* nvtop: also notify_sections, upstream: #if INI_CALL_HANDLER_ON_NEW_SECTION */
        if ((INI_CALL_HANDLER_ON_NEW_SECTION || notify_sections) && !HANDLER(user, section, NULL, NULL) && !error)
          error = lineno;
      } else {
        /* No ']' found on section line */
        if (!error)
          error = lineno;
        /* nvtop: rather than give the keys that follow to the previous section,
           start an unnamed one, which the broken header is rejected in */
        if (notify_sections) {
          section[0] = '\0';
#if INI_ALLOW_MULTILINE
          *prev_name = '\0';
#endif
          HANDLER(user, section, NULL, NULL);
          HANDLER(user, section, NULL, "");
        }
      }
    } else if (*start) {
      /* Not a comment, must be a name[=:]value pair */
      end = ini_find_chars_or_comment(start, "=:");
      if (*end == '=' || *end == ':') {
        *end = '\0';
        name = ini_rstrip(start, end);
        value = end + 1;
#if INI_ALLOW_INLINE_COMMENTS
        end = ini_find_chars_or_comment(value, NULL);
        *end = '\0';
#endif
        value = ini_lskip(value);
        ini_rstrip(value, end);

#if INI_ALLOW_MULTILINE
        ini_strncpy0(prev_name, name, sizeof(prev_name));
#endif
        /* Valid name[=:]value pair found, call handler */
        if (!HANDLER(user, section, name, value) && !error)
          error = lineno;
      } else {
        /* No '=' or ':' found on name[=:]value line */
#if INI_ALLOW_NO_VALUE
        *end = '\0';
        name = ini_rstrip(start, end);
#if INI_ALLOW_MULTILINE
        ini_strncpy0(prev_name, name, sizeof(prev_name));
#endif
        if (!HANDLER(user, section, name, NULL) && !error)
          error = lineno;
#else
        if (!error)
          error = lineno;
        if (notify_sections) /* nvtop */
          HANDLER(user, section, NULL, "");
#endif
      }
    }

#if INI_STOP_ON_FIRST_ERROR
    if (error)
      break;
#endif
  }

#if !INI_USE_STACK
  ini_free(line);
#endif

  return error;
}

/* See documentation in header file. nvtop: wraps ini_parse_stream_impl(). */
int ini_parse_stream(ini_reader reader, void *stream, ini_handler handler, void *user) {
  return ini_parse_stream_impl(reader, stream, handler, user, 0);
}

/* See documentation in header file. */
int ini_parse_file(FILE *file, ini_handler handler, void *user) {
  int error = ini_parse_stream((ini_reader)fgets, file, handler, user);
  return ferror(file) ? -3 : error;
}

/* nvtop: see documentation in header file. */
int ini_parse_file_notify_sections(FILE *file, ini_handler handler, void *user) {
  int error = ini_parse_stream_impl((ini_reader)fgets, file, handler, user, 1);
  return ferror(file) ? -3 : error;
}

/* See documentation in header file. */
int ini_parse(const char *filename, ini_handler handler, void *user) {
  FILE *file;
  int error;

  file = fopen(filename, "r");
  if (!file)
    return -1;
  error = ini_parse_file(file, handler, user);
  fclose(file);
  return error;
}

/* An ini_reader function to read the next line from a string buffer. This
   is the fgets() equivalent used by ini_parse_string(). */
static char *ini_reader_string(char *str, int num, void *stream) {
  ini_parse_string_ctx *ctx = (ini_parse_string_ctx *)stream;
  const char *ctx_ptr = ctx->ptr;
  size_t ctx_num_left = ctx->num_left;
  char *strp = str;
  char c;

  if (ctx_num_left == 0 || num < 2)
    return NULL;

  while (num > 1 && ctx_num_left != 0) {
    c = *ctx_ptr++;
    ctx_num_left--;
    *strp++ = c;
    if (c == '\n')
      break;
    num--;
  }

  *strp = '\0';
  ctx->ptr = ctx_ptr;
  ctx->num_left = ctx_num_left;
  return str;
}

/* See documentation in header file. */
int ini_parse_string(const char *string, ini_handler handler, void *user) {
  return ini_parse_string_length(string, strlen(string), handler, user);
}

/* See documentation in header file. */
int ini_parse_string_length(const char *string, size_t length, ini_handler handler, void *user) {
  ini_parse_string_ctx ctx;

  ctx.ptr = string;
  ctx.num_left = length;
  return ini_parse_stream((ini_reader)ini_reader_string, &ctx, handler, user);
}
