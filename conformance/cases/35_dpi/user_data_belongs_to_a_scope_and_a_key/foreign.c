/* A key is the address of an object of this file, as the standard recommends
   (LRM Annex H.9.3), and what is put is the address of a numbered object. */
#include <stddef.h>
#include <string.h>
#include <svdpi.h>

static const int keys[2];

static void* key(int n) {
  return (void*)&keys[n];
}

static int put_under(svScope scope, void* by, int which) {
  static int objects[4] = {0, 1, 2, 3};
  return svPutUserData(scope, by, &objects[which]);
}

static int put(svScope scope, int which) {
  return put_under(scope, key(0), which);
}

static int get(svScope scope, void* by) {
  const int* object = (const int*)svGetUserData(scope, by);
  return object == NULL ? -1 : *object;
}

int store(int which) {
  return put(svGetScope(), which);
}

int fetch(void) {
  return get(svGetScope(), key(0));
}

int store_by_another_key(int which) {
  return put_under(svGetScope(), key(1), which);
}

int fetch_by_another_key(void) {
  return get(svGetScope(), key(1));
}

int store_in(const char* scope, int which) {
  return put(svGetScopeFromName(scope), which);
}

int fetch_from(const char* scope) {
  return get(svGetScopeFromName(scope), key(0));
}

int is_found_by_name(const char* name) {
  svScope scope = svGetScopeFromName(name);
  return scope != NULL && strcmp(svGetNameFromScope(scope), name) == 0;
}

int is_no_scope(const char* name) {
  return svGetScopeFromName(name) == NULL;
}

int refuses_a_null_scope(void) {
  return put(NULL, 1) == -1 && svGetUserData(NULL, key(0)) == NULL;
}
