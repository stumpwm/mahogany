#include "cleanup.h"

#include <stdlib.h>

void free_cleanup(void *ptr) {
    free(*(void **)ptr);
}
