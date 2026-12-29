/* What foreign code of a design under this directory asks through the VPI, each
   question whose answer is an error saying it as Lyra says an error of a design,
   at the line it is asked on. */
#ifndef LYRA_TESTS_REFUSALS_VPI_ANSWERS_H_
#define LYRA_TESTS_REFUSALS_VPI_ANSWERS_H_

#include <stddef.h>
#include <string.h>
#include <sv_vpi_user.h>

static void SayError(const char* file, int line) {
  s_vpi_error_info error;
  if (vpi_chk_error(&error) == 0) return;
  const char* directories = strrchr(file, '/');
  vpi_printf(
      "%s:%d: error: %s\n", directories == NULL ? file : directories + 1, line,
      error.message);
}

#define ASK(question)             \
  do {                            \
    question;                     \
    SayError(__FILE__, __LINE__); \
  } while (0)

/* The object `name` names, which has to be one. */
#define NAMED(name) vpi_handle_by_name((PLI_BYTE8*)(name), NULL)

#endif
