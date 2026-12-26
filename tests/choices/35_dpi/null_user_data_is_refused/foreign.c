/* A key is the address of an object of this file, as the standard recommends
   (LRM Annex H.9.3). */
#include <stddef.h>
#include <svdpi.h>

static const int keys[2];

int put_null_first(void) {
  void* key = (void*)&keys[0];
  return svPutUserData(svGetScope(), key, NULL) == -1 &&
         svGetUserData(svGetScope(), key) == NULL;
}

int put_null_over_data(void) {
  static int data;
  void* key = (void*)&keys[1];
  if (svPutUserData(svGetScope(), key, &data) != 0) {
    return 0;
  }
  return svPutUserData(svGetScope(), key, NULL) == -1 &&
         svGetUserData(svGetScope(), key) == &data;
}
