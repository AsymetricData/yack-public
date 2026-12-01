#include "yyjson.h"

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static uint64_t yack_json_id_counter = 0;

int64_t yack_yyjson_next_id(void) {
    return (int64_t)__atomic_add_fetch(&yack_json_id_counter, 1,
                                       __ATOMIC_RELAXED);
}

void yack_yyjson_panic(const char *message) {
    fputs("yack/json_fast: ", stderr);
    fputs(message ? message : "invalid document handle", stderr);
    fputc('\n', stderr);
    abort();
}

static int64_t copy_text(const char *text, int64_t len,
                         char *buf, int64_t cap) {
    int64_t written;
    if (!text) return -1;
    if (len < 0) len = (int64_t)strlen(text);
    written = len < cap ? len : cap;
    if (buf && cap > 0) {
        if (written > 0) memcpy(buf, text, (size_t)written);
        if (written < cap) buf[written] = '\0';
        else buf[cap - 1] = '\0';
    }
    return len;
}

int64_t yack_yyjson_read(const char *data, int64_t len, int64_t flags,
                         void *out_doc, int64_t out_cap,
                         char *err, int64_t err_cap) {
    yyjson_read_err info;
    yyjson_doc *doc;
    char message[256];

    if (!out_doc || out_cap < (int64_t)sizeof(void *))
        return copy_text("output buffer too small", -1, err, err_cap);
    *(void **)out_doc = NULL;
    if (err && err_cap > 0) err[0] = '\0';
    if (!data || len <= 0)
        return copy_text("empty input", -1, err, err_cap);

    memset(&info, 0, sizeof info);
    doc = yyjson_read_opts((char *)(void *)data, (size_t)len,
                           (yyjson_read_flag)flags, NULL, &info);
    if (!doc) {
        snprintf(message, sizeof message, "%s at byte %llu",
                 info.msg ? info.msg : "invalid JSON",
                 (unsigned long long)info.pos);
        return copy_text(message, -1, err, err_cap);
    }
    *(void **)out_doc = doc;
    return 0;
}

void yack_yyjson_doc_free(void *doc) {
    yyjson_doc_free((yyjson_doc *)doc);
}

void *yack_yyjson_root(void *doc) {
    return (void *)yyjson_doc_get_root((const yyjson_doc *)doc);
}

int64_t yack_yyjson_type(const void *val) {
    return (int64_t)yyjson_get_type((const yyjson_val *)val);
}

int64_t yack_yyjson_bool(const void *val) {
    if (!yyjson_is_bool((const yyjson_val *)val)) return -1;
    return yyjson_get_bool((const yyjson_val *)val) ? 1 : 0;
}

int64_t yack_yyjson_is_int(const void *val) {
    return yyjson_is_int((const yyjson_val *)val) ? 1 : 0;
}

int64_t yack_yyjson_int(const void *val) {
    return yyjson_is_int((const yyjson_val *)val)
         ? yyjson_get_sint((const yyjson_val *)val) : 0;
}

int64_t yack_yyjson_size(const void *val) {
    if (yyjson_is_arr((const yyjson_val *)val))
        return (int64_t)yyjson_arr_size((const yyjson_val *)val);
    if (yyjson_is_obj((const yyjson_val *)val))
        return (int64_t)yyjson_obj_size((const yyjson_val *)val);
    return -1;
}

void *yack_yyjson_obj_get(const void *val, const char *key) {
    if (!key) return NULL;
    return (void *)yyjson_obj_get((const yyjson_val *)val, key);
}

int64_t yack_yyjson_str_len(const void *val) {
    if (!yyjson_is_str((const yyjson_val *)val)) return -1;
    return (int64_t)yyjson_get_len((const yyjson_val *)val);
}

int64_t yack_yyjson_str_into(const void *val, char *buf, int64_t cap) {
    if (!yyjson_is_str((const yyjson_val *)val)) return -1;
    return copy_text(yyjson_get_str((const yyjson_val *)val),
                     (int64_t)yyjson_get_len((const yyjson_val *)val),
                     buf, cap);
}

int64_t yack_yyjson_number_into(const void *val, char *buf, int64_t cap) {
    char text[64];
    char *end;
    if (!yyjson_is_num((const yyjson_val *)val)) return -1;
    end = yyjson_write_number((const yyjson_val *)val, text);
    if (!end) return -1;
    return copy_text(text, (int64_t)(end - text), buf, cap);
}

typedef struct {
    yyjson_arr_iter iter;
} yack_arr_iter;

void *yack_yyjson_arr_iter_new(const void *val) {
    yack_arr_iter *result;
    if (!yyjson_is_arr((const yyjson_val *)val)) return NULL;
    result = (yack_arr_iter *)malloc(sizeof *result);
    if (!result) return NULL;
    if (!yyjson_arr_iter_init((const yyjson_val *)val, &result->iter)) {
        free(result);
        return NULL;
    }
    return result;
}

void *yack_yyjson_arr_iter_next(void *handle) {
    yack_arr_iter *iter = (yack_arr_iter *)handle;
    if (!iter) return NULL;
    return (void *)yyjson_arr_iter_next(&iter->iter);
}

void yack_yyjson_arr_iter_free(void *handle) {
    free(handle);
}

typedef struct {
    yyjson_obj_iter iter;
    yyjson_val *key;
} yack_obj_iter;

void *yack_yyjson_obj_iter_new(const void *val) {
    yack_obj_iter *result;
    if (!yyjson_is_obj((const yyjson_val *)val)) return NULL;
    result = (yack_obj_iter *)malloc(sizeof *result);
    if (!result) return NULL;
    if (!yyjson_obj_iter_init((const yyjson_val *)val, &result->iter)) {
        free(result);
        return NULL;
    }
    result->key = NULL;
    return result;
}

void *yack_yyjson_obj_iter_next(void *handle) {
    yack_obj_iter *iter = (yack_obj_iter *)handle;
    if (!iter) return NULL;
    iter->key = yyjson_obj_iter_next(&iter->iter);
    return (void *)iter->key;
}

void *yack_yyjson_obj_iter_value(void *handle) {
    yack_obj_iter *iter = (yack_obj_iter *)handle;
    return iter ? (void *)yyjson_obj_iter_get_val(iter->key) : NULL;
}

void yack_yyjson_obj_iter_free(void *handle) {
    free(handle);
}
