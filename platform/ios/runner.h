#ifndef HABU_IOS_RUNNER_H
#define HABU_IOS_RUNNER_H
#include <stddef.h>

typedef void (*habu_output)(void *context, const unsigned char *bytes, size_t count);
int habu_run_bundled(habu_output output, void *context);
#endif
