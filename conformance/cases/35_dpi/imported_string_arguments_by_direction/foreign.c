/* Every text but the allocated one is handed over in a buffer the next call
   writes again. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <svdpi.h>

/* The pointer itself is this side's copy, so aiming it elsewhere changes
   nothing of the design's (LRM Annex H.8.10). */
int is_same(const char* s, const char* wanted) {
  const int same = strcmp(s, wanted) == 0;
  s = "aimed elsewhere";
  return same && s[0] == 'a';
}

int length(const char* s) {
  return (int)strlen(s);
}

void number_text(int n, const char** s) {
  static char buffer[32];
  buffer[0] = '\0';
  if (n >= 0) {
    snprintf(buffer, sizeof buffer, "out-%d", n);
  }
  *s = buffer;
}

void two_texts(const char** a, const char** b) {
  *a = "left";
  *b = "right";
}

static char* allocation(void) {
  static char* text = NULL;
  if (text == NULL) {
    static const char content[] = "allocated";
    text = malloc(sizeof content);
    memcpy(text, content, sizeof content);
  }
  return text;
}

void allocated_text(const char** s) {
  *s = allocation();
}

int allocated_text_is_intact(void) {
  const int intact = strcmp(allocation(), "allocated") == 0;
  free(allocation());
  return intact;
}

int keep(const char** s) {
  return strcmp(*s, "keep") == 0;
}

void bracket(const char** s) {
  static char buffer[64];
  char given[32];
  snprintf(given, sizeof given, "%s", *s);
  snprintf(buffer, sizeof buffer, "<%s>", given);
  *s = buffer;
}

const char* numbered(int n) {
  static char buffer[32];
  snprintf(buffer, sizeof buffer, "res-%d", n);
  return buffer;
}

int exchange(const char* i, const char** o, const char** io) {
  static char out[64];
  static char replaced[64];
  snprintf(out, sizeof out, "from %.20s", i);
  snprintf(replaced, sizeof replaced, "%.20s done", *io);
  *o = out;
  *io = replaced;
  return 0;
}
