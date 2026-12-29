#include <time.h>
#include <caml/mlvalues.h>
#include <caml/fail.h>

CAMLprim value anderson_ns(value unit) {
  struct timespec t;
  if (clock_gettime(CLOCK_MONOTONIC, &t)) caml_failwith("clock_gettime");
  return Val_long(t.tv_sec * 1000000000L + t.tv_nsec);
}
