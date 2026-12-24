/* Looks up each name `times` times and answers how many reached an object. */
#include <stddef.h>
#include <vpi_user.h>

int look(
    const char* a, const char* b, const char* c, const char* d, int times) {
  const char* names[] = {a, b, c, d};
  int found = 0;
  for (int i = 0; i < times; ++i) {
    for (size_t name = 0; name < sizeof names / sizeof names[0]; ++name) {
      vpiHandle object = vpi_handle_by_name((PLI_BYTE8*)names[name], NULL);
      if (object == NULL) continue;
      ++found;
      vpi_release_handle(object);
    }
  }
  return found;
}
