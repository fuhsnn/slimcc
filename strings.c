#include "slimcc.h"

void *grow_array(void *data, size_t sz, int32_t *cap) {
  int64_t newcap = (int64_t)*cap * 2;
  if (newcap <= INT32_MAX) {
    if (newcap == 0)
      newcap = 8;
    void *p = realloc(data, sz * newcap);
    if (p) {
      *cap = newcap;
      return p;
    }
  }
  internal_error();
}

void strarray_push(StringArray *arr, const char *s) {
  if (arr->capacity == arr->len)
    GrowArr(arr->data, &arr->capacity);

  arr->data[arr->len++] = s;
}

// Takes a printf-style format string and returns a formatted string.
char *format(const char *fmt, ...) {
  char *buf;
  size_t buflen;
  FILE *out = open_memstream(&buf, &buflen);

  va_list ap;
  va_start(ap, fmt);
  vfprintf(out, fmt, ap);
  va_end(ap);
  fclose(out);
  return buf;
}

#ifdef USE_ASAN
char *_strstr(const char *h, const char *n) {
  int c;
  if (!(c = *n))
    return (char *)h;

  while ((h = strchr(h, c))) {
    const char *r = h + 1;
    const char *p = n + 1;
    for (;;) {
      if (!*p)
        return (char *)h;
      if (!*r)
        return NULL;
      if (*p != *r)
        break;
      p++;
      r++;
    }

    h++;
  }
  return NULL;
}
#endif
