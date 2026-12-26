/* Each import reads the scope it runs in through the C layer and hands the
   answer to the design, which judges it (LRM Annex H.9.3). */
#include <stddef.h>
#include <svdpi.h>

/* The exported subroutine called from here, declared as the design exports it
   in three scopes (LRM 35.5.6, Annex H). */
int32_t offset_by_scope(int32_t);

static const int user_key = 0;

/* Where the scope of the package's imports, and of the compilation unit's, is
   kept from one call to the next. */
static svScope* package_scope(void) {
  static svScope scope;
  return &scope;
}

static svScope* unit_scope(void) {
  static svScope scope;
  return &scope;
}

void package_keep_scope(void) {
  *package_scope() = svGetScope();
}

void unit_keep_scope(void) {
  *unit_scope() = svGetScope();
}

int32_t package_scope_is_kept(void) {
  return *package_scope() != NULL && svGetScope() == *package_scope();
}

int32_t unit_scope_is_kept(void) {
  return *unit_scope() != NULL && svGetScope() == *unit_scope();
}

int32_t scopes_differ(void) {
  svScope own = svGetScope();
  return own != *package_scope() && own != *unit_scope() &&
         *package_scope() != *unit_scope();
}

static void put(int32_t token) {
  svPutUserData(svGetScope(), (void*)&user_key, (void*)(intptr_t)token);
}

static int32_t get(void) {
  return (int32_t)(intptr_t)svGetUserData(svGetScope(), (void*)&user_key);
}

void package_put(int32_t token) {
  put(token);
}

void unit_put(int32_t token) {
  put(token);
}

int32_t package_get(void) {
  return get();
}

int32_t unit_get(void) {
  return get();
}

int32_t three_answers(int32_t x) {
  svScope own = svSetScope(*unit_scope());
  int32_t answers = offset_by_scope(x);
  svSetScope(*package_scope());
  answers = (answers * 1000) + offset_by_scope(x);
  svSetScope(own);
  return (answers * 1000) + offset_by_scope(x);
}
