

#include <stdint.h>

int ffitest_add (int left, int right) { return left * 3 + right; }



double ffitest_f64 (double value) { return value * 2.0; }
float ffitest_f32 (float value) { return value + 0.25f; }


double ffitest_f32_as_f64 (float value) { return (double)value; }


int8_t ffitest_i8 (int8_t value) { return (int8_t)(value + 1); }
int16_t ffitest_i16 (int16_t value) { return (int16_t)(value + 1); }
int64_t ffitest_i8_as_i64 (int8_t value) { return (int64_t)value; }
int64_t ffitest_i16_as_i64 (int16_t value) { return (int64_t)value; }


void ffitest_fill (int8_t *buffer, int64_t length) {
  for (int64_t index = 0; index < length; index++)
    buffer[index] = (int8_t)('A' + index);
}


static int ffitest_handle_storage = 42;
void *ffitest_handle_make (void) { return &ffitest_handle_storage; }
void *ffitest_handle_id (void *handle) { return handle; }
int ffitest_handle_valid (void *handle) { return handle != 0; }
