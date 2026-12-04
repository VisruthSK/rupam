#include <string.h>
#include <caml/mlvalues.h>
#include <caml/bigarray.h>

value rupam_ingest_blit(value source, value offset, value target, value at, value length) {
  memcpy(Bytes_val(target) + Long_val(at), (char *)Caml_ba_data_val(source) + Long_val(offset),
         Long_val(length));
  return Val_unit;
}
