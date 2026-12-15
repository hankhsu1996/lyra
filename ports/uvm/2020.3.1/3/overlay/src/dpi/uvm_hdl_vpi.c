//----------------------------------------------------------------------
// Copyright 2007-2018 Cadence Design Systems, Inc.
// Copyright 2009-2023 Mentor Graphics Corporation
// Copyright 2013-2024 NVIDIA Corporation
// Copyright 2010-2011 Synopsys, Inc.
//   All Rights Reserved Worldwide
//
//   Licensed under the Apache License, Version 2.0 (the
//   "License"); you may not use this file except in
//   compliance with the License.  You may obtain a copy of
//   the License at
//
//       http://www.apache.org/licenses/LICENSE-2.0
//
//   Unless required by applicable law or agreed to in
//   writing, software distributed under the License is
//   distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR
//   CONDITIONS OF ANY KIND, either express or implied.  See
//   the License for the specific language governing
//   permissions and limitations under the License.
//
//   Changed by the Lyra project, which ships uvm-core 2020.3.1 as a
//   port: written from this release's uvm_hdl_questa.c, to reach the
//   design through the IEEE 1800 VPI alone and to answer as
//   uvm_hdl.svh documents for every path it is handed.
//----------------------------------------------------------------------

#include <stdarg.h>
#include "uvm_dpi.h"

/*
 * UVM HDL access for a tool that reads the design through the IEEE 1800
 * VPI alone (LRM 36 to 38), with no header of its own. uvm_hdl.svh states
 * what each routine does. Each answers 1 where it did it and 0 where it
 * did not. Every routine but uvm_hdl_check_path reports a failure once,
 * under the path as its caller wrote it, and none writes to that path.
 */

/*
 * The width taken for the value a caller hands over: uvm_pkg's
 * UVM_HDL_MAX_WIDTH, read from the design, or the 1024 bits uvm_hdl.svh
 * gives it by default where the design has none to read.
 */
static int uvm_hdl_max_width(void)
{
  static int width = 0;
  if (width == 0) {
    vpiHandle handle =
        vpi_handle_by_name((PLI_BYTE8*)"uvm_pkg::UVM_HDL_MAX_WIDTH", 0);
    width = 1024;
    if (handle != 0) {
      s_vpi_value value;
      s_vpi_error_info error;
      value.format = vpiIntVal;
      value.value.integer = 0;
      vpi_get_value(handle, &value);
      if (vpi_chk_error(&error) == 0 && value.value.integer > 0)
        width = value.value.integer;
      vpi_release_handle(handle);
    }
  }
  return width;
}

/*
 * Reports one failure, as the library reports its own errors.
 */
static void uvm_hdl_report(const char *id, const char *format, ...)
{
  va_list args;
  int length;
  char *message;
  va_start(args, format);
  length = vsnprintf(0, 0, format, args);
  va_end(args);
  if (length < 0)
    return;
  message = (char*)malloc((size_t)length + 1);
  if (message == 0)
    return;
  va_start(args, format);
  vsnprintf(message, (size_t)length + 1, format, args);
  va_end(args);
  m_uvm_report_dpi(M_UVM_ERROR, (char*)id, message, M_UVM_NONE,
                   (char*)__FILE__, __LINE__);
  free(message);
}

static const char uvm_hdl_not_found[] =
    "%s: unable to locate hdl path (%s)\n %s";
static const char uvm_hdl_misnamed[] =
    "Either the name is incorrect, or you may not have PLI/ACC visibility "
    "to that name";
static const char uvm_hdl_too_wide[] =
    "uvm_reg : hdl path '%s' is %d bits, but the maximum size is %d.  You "
    "can increase the maximum via a compile-time flag: "
    "+define+UVM_HDL_MAX_WIDTH=<value>";
static const char uvm_hdl_no_bits[] =
    "%s: unable to %s hdl path (%s)\n It holds no value of bits";

/*
 * An object a path reaches, and how many bits of the path's value it
 * holds; none where the object holds no value of bits.
 */
typedef struct {
  vpiHandle handle;
  int size;
} uvm_hdl_piece;

/*
 * What a path names: the objects holding its value, the least significant
 * first, and how many bits they hold together; or, where a name in it
 * reached nothing, the reason the VPI gave, if it gave one.
 */
typedef struct {
  uvm_hdl_piece *pieces;
  int count;
  int size;
  char *reason;
} uvm_hdl_target;

static void uvm_hdl_release_target(uvm_hdl_target *target)
{
  int i;
  for (i = 0; i < target->count; ++i)
    vpi_release_handle(target->pieces[i].handle);
  free(target->pieces);
  free(target->reason);
  target->pieces = 0;
  target->count = 0;
  target->size = 0;
  target->reason = 0;
}

/*
 * Gives `target`, holding nothing, room for `capacity` objects.
 */
static int uvm_hdl_reserve(uvm_hdl_target *target, long long capacity)
{
  if (capacity <= 0 || capacity > INT_MAX)
    return 0;
  target->pieces =
      (uvm_hdl_piece*)malloc(sizeof(uvm_hdl_piece) * (size_t)capacity);
  return target->pieces != 0;
}

/*
 * Adds the object `name` names to `target`, above the ones it holds; where
 * it names none, keeps in `target` the reason the VPI gave, if it gave one.
 */
static int uvm_hdl_add_object(uvm_hdl_target *target, const char *name)
{
  vpiHandle handle = vpi_handle_by_name((PLI_BYTE8*)name, 0);
  s_vpi_error_info error;
  int size;
  if (handle == 0) {
    if (vpi_chk_error(&error) != 0 && error.message != 0) {
      size_t length = strlen(error.message);
      target->reason = (char*)malloc(length + 1);
      if (target->reason != 0)
        memcpy(target->reason, error.message, length + 1);
    }
    return 0;
  }
  size = vpi_get(vpiSize, handle);
  if (size < 0)
    size = 0;
  if (size > INT_MAX - target->size) {
    vpi_release_handle(handle);
    return 0;
  }
  target->pieces[target->count].handle = handle;
  target->pieces[target->count].size = size;
  ++target->count;
  target->size += size;
  return 1;
}

/*
 * A part select at the end of a name: the length of the name before it,
 * its form -- ':' for [msb:lsb], '+' for [base+:width], '-' for
 * [base-:width] -- and its two numbers.
 */
typedef struct {
  size_t prefix_length;
  char form;
  long long first;
  long long second;
} uvm_hdl_select;

/*
 * Reads the decimal number at `*at`, signed where `may_be_negative`, and
 * moves past it.
 */
static int uvm_hdl_parse_number(const char **at, int may_be_negative,
                                long long *number)
{
  const char *digit = *at;
  long long value = 0;
  int negative = may_be_negative && *digit == '-';
  if (negative)
    ++digit;
  if (*digit < '0' || *digit > '9')
    return 0;
  for (; *digit >= '0' && *digit <= '9'; ++digit) {
    value = value * 10 + (*digit - '0');
    if (value > INT_MAX)
      return 0;
  }
  *at = digit;
  *number = negative ? -value : value;
  return 1;
}

/*
 * Whether `name` ends in a part select written with numbers, and which.
 */
static int uvm_hdl_parse_select(const char *name, uvm_hdl_select *select)
{
  size_t length = strlen(name);
  const char *open;
  const char *at;
  if (length == 0 || name[length - 1] != ']')
    return 0;
  open = name + length - 1;
  while (open != name && *open != '[')
    --open;
  if (open == name)
    return 0;
  at = open + 1;
  if (!uvm_hdl_parse_number(&at, 1, &select->first))
    return 0;
  if (at[0] == ':') {
    select->form = ':';
    at += 1;
  } else if ((at[0] == '+' || at[0] == '-') && at[1] == ':') {
    select->form = at[0];
    at += 2;
  } else {
    return 0;
  }
  if (!uvm_hdl_parse_number(&at, select->form == ':', &select->second) ||
      at[0] != ']' || at[1] != '\0')
    return 0;
  select->prefix_length = (size_t)(open - name);
  return 1;
}

/*
 * Whether the vector `prefix` names is declared with its most significant
 * bit at the lowest index, as [0:15] is. A vector declared with no range
 * is not (LRM 6.11, 7.2.1).
 */
static int uvm_hdl_ascending(const char *prefix)
{
  vpiHandle vector = vpi_handle_by_name((PLI_BYTE8*)prefix, 0);
  vpiHandle left;
  vpiHandle right;
  s_vpi_value left_value;
  s_vpi_value right_value;
  if (vector == 0)
    return 0;
  left = vpi_handle(vpiLeftRange, vector);
  right = vpi_handle(vpiRightRange, vector);
  vpi_release_handle(vector);
  left_value.format = vpiIntVal;
  left_value.value.integer = 0;
  right_value.format = vpiIntVal;
  right_value.value.integer = 0;
  if (left != 0) {
    vpi_get_value(left, &left_value);
    vpi_release_handle(left);
  }
  if (right != 0) {
    vpi_get_value(right, &right_value);
    vpi_release_handle(right);
  }
  return left_value.value.integer < right_value.value.integer;
}

/*
 * Adds to `target` the bits the part select `select` at the end of `name`
 * covers, the least significant first, each named by its index (LRM
 * 37.17), since a part select has no full name for vpi_handle_by_name to
 * find (LRM 37.59, 38.21). Its bounds are read in the direction the vector
 * is declared in, and a part select whose first bound is the less
 * significant names nothing (LRM 11.5.1).
 */
static int uvm_hdl_add_select(uvm_hdl_target *target, const char *name,
                              const uvm_hdl_select *select)
{
  char *bit_name = (char*)malloc(select->prefix_length + 24);
  long long low;
  long long high;
  long long msb;
  long long lsb;
  long long step;
  long long i;
  int ascending;
  int added = 1;
  if (bit_name == 0)
    return 0;
  memcpy(bit_name, name, select->prefix_length);
  bit_name[select->prefix_length] = '\0';
  ascending = uvm_hdl_ascending(bit_name);
  if (select->form == ':') {
    msb = select->first;
    lsb = select->second;
  } else {
    low = select->form == '+' ? select->first
                              : select->first - select->second + 1;
    high = low + select->second - 1;
    msb = ascending ? low : high;
    lsb = ascending ? high : low;
  }
  step = ascending ? -1 : 1;
  if ((msb - lsb) * step < 0 ||
      !uvm_hdl_reserve(target, (msb - lsb) * step + 1)) {
    free(bit_name);
    return 0;
  }
  for (i = lsb; added && i != msb + step; i += step) {
    snprintf(bit_name + select->prefix_length, 24, "[%lld]", i);
    added = uvm_hdl_add_object(target, bit_name);
  }
  free(bit_name);
  return added;
}

/*
 * What `path` names, with or without a leading $root.: the bits of the
 * part select it ends in, else the object its whole name names. The caller
 * releases `target` whether or not `path` names anything.
 */
static int uvm_hdl_resolve(const char *path, uvm_hdl_target *target)
{
  const char *name = strncmp(path, "$root.", 6) == 0 ? path + 6 : path;
  uvm_hdl_select select;
  target->pieces = 0;
  target->count = 0;
  target->size = 0;
  target->reason = 0;
  if (uvm_hdl_parse_select(name, &select))
    return uvm_hdl_add_select(target, name, &select);
  return uvm_hdl_reserve(target, 1) && uvm_hdl_add_object(target, name);
}

/*
 * Reports that `path` reaches nothing, with the VPI's reason where it gave
 * one.
 */
static void uvm_hdl_report_unreached(const char *id, const char *direction,
                                     const char *path,
                                     const uvm_hdl_target *target)
{
  uvm_hdl_report(id, uvm_hdl_not_found, direction, path,
                 target->reason != 0 ? target->reason
                                        : uvm_hdl_misnamed);
}

/*
 * Lays `width` bits of `from`, starting at its bit `from_lsb`, into `to`
 * from its bit `to_lsb`.
 */
static void uvm_hdl_copy_bits(p_vpi_vecval to, int to_lsb,
                              const s_vpi_vecval *from, int from_lsb,
                              int width)
{
  int i;
  for (i = 0; i < width; ++i) {
    int from_bit = from_lsb + i;
    int to_bit = to_lsb + i;
    PLI_UINT32 from_mask = (PLI_UINT32)1 << (from_bit % 32);
    PLI_UINT32 to_mask = (PLI_UINT32)1 << (to_bit % 32);
    if (from[from_bit / 32].aval & from_mask)
      to[to_bit / 32].aval |= to_mask;
    else
      to[to_bit / 32].aval &= ~to_mask;
    if (from[from_bit / 32].bval & from_mask)
      to[to_bit / 32].bval |= to_mask;
    else
      to[to_bit / 32].bval &= ~to_mask;
  }
}

/*
 * Sets every bit of a value of the width a caller hands over to 0, or to
 * x.
 */
static void uvm_hdl_fill(p_vpi_vecval value, int x)
{
  int words = (uvm_hdl_max_width() + 31) / 32;
  PLI_UINT32 bits = x ? ~(PLI_UINT32)0 : 0;
  int i;
  for (i = 0; i < words; ++i) {
    value[i].aval = bits;
    value[i].bval = bits;
  }
}

/*
 * Writes `value` to what `path` names, as `flag` says. A release is handed
 * no value and hands none back, since a read follows where it is wanted.
 */
static int uvm_hdl_put(const char *path, const s_vpi_vecval *value,
                       PLI_INT32 flag, const char *verb)
{
  uvm_hdl_target target;
  s_vpi_error_info error;
  int offset = 0;
  int written = 1;
  int i;
  if (!uvm_hdl_resolve(path, &target)) {
    uvm_hdl_report_unreached("UVM/DPI/HDL_SET", "set", path, &target);
    uvm_hdl_release_target(&target);
    return 0;
  }
  if (target.size > uvm_hdl_max_width()) {
    uvm_hdl_report("UVM/DPI/HDL_SET", uvm_hdl_too_wide, path, target.size,
                   uvm_hdl_max_width());
    written = 0;
  }
  for (i = 0; written && i < target.count; ++i) {
    int size = target.pieces[i].size;
    s_vpi_value piece;
    piece.format = vpiSuppressVal;
    piece.value.vector = 0;
    if (size == 0) {
      uvm_hdl_report("UVM/DPI/HDL_SET", uvm_hdl_no_bits, "set", verb, path);
      written = 0;
      continue;
    }
    if (value != 0) {
      piece.format = vpiVectorVal;
      piece.value.vector = (s_vpi_vecval*)calloc((size_t)(size + 31) / 32,
                                                 sizeof(s_vpi_vecval));
      if (piece.value.vector == 0) {
        uvm_hdl_report("UVM/DPI/HDL_SET",
                       "set: unable to %s hdl path (%s)\n Out of memory",
                       verb, path);
        written = 0;
        continue;
      }
      uvm_hdl_copy_bits(piece.value.vector, 0, value, offset, size);
    }
    vpi_put_value(target.pieces[i].handle, &piece, 0, flag);
    free(piece.value.vector);
    if (vpi_chk_error(&error) != 0) {
      uvm_hdl_report("UVM/DPI/HDL_SET",
                     "set: unable to %s hdl path (%s)\n %s", verb, path,
                     error.message);
      written = 0;
    }
    offset += size;
  }
  uvm_hdl_release_target(&target);
  return written;
}

int uvm_hdl_check_path(char *path)
{
  uvm_hdl_target target;
  int found = uvm_hdl_resolve(path, &target);
  uvm_hdl_release_target(&target);
  return found;
}

/*
 * Reads the value `path` names into `value`, every bit of it written: the
 * path's value zero-extended where it is read, and x throughout where not.
 */
int uvm_hdl_read(char *path, p_vpi_vecval value)
{
  uvm_hdl_target target;
  s_vpi_error_info error;
  int offset = 0;
  int read = 1;
  int i;
  uvm_hdl_fill(value, 0);
  if (!uvm_hdl_resolve(path, &target)) {
    uvm_hdl_report_unreached("UVM/DPI/HDL_GET", "get", path, &target);
    uvm_hdl_release_target(&target);
    uvm_hdl_fill(value, 1);
    return 0;
  }
  if (target.size > uvm_hdl_max_width()) {
    uvm_hdl_report("UVM/DPI/HDL_GET", uvm_hdl_too_wide, path, target.size,
                   uvm_hdl_max_width());
    read = 0;
  }
  for (i = 0; read && i < target.count; ++i) {
    s_vpi_value piece;
    if (target.pieces[i].size == 0) {
      uvm_hdl_report("UVM/DPI/HDL_GET", uvm_hdl_no_bits, "get", "read",
                     path);
      read = 0;
      continue;
    }
    piece.format = vpiVectorVal;
    vpi_get_value(target.pieces[i].handle, &piece);
    if (vpi_chk_error(&error) != 0) {
      uvm_hdl_report("UVM/DPI/HDL_GET",
                     "get: unable to read hdl path (%s)\n %s", path,
                     error.message);
      read = 0;
      continue;
    }
    uvm_hdl_copy_bits(value, offset, piece.value.vector, 0,
                      target.pieces[i].size);
    offset += target.pieces[i].size;
  }
  uvm_hdl_release_target(&target);
  if (!read)
    uvm_hdl_fill(value, 1);
  return read;
}

int uvm_hdl_deposit(char *path, p_vpi_vecval value)
{
  return uvm_hdl_put(path, value, vpiNoDelay, "deposit");
}

int uvm_hdl_force(char *path, p_vpi_vecval value)
{
  return uvm_hdl_put(path, value, vpiForceFlag, "force");
}

int uvm_hdl_release(char *path)
{
  return uvm_hdl_put(path, 0, vpiReleaseFlag, "release");
}

int uvm_hdl_release_and_read(char *path, p_vpi_vecval value)
{
  if (!uvm_hdl_release(path))
    return 0;
  return uvm_hdl_read(path, value);
}
