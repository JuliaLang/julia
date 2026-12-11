// This file is a part of Julia. License is MIT: https://julialang.org/license

// The package images mapped by the loaders in this directory (macho-image.c, pe-image.c),
// which the system dynamic loader does not know about.

#ifndef JL_LOADER_MAPPED_IMAGES_H
#define JL_LOADER_MAPPED_IMAGES_H

#include "julia.h"

#ifdef __cplusplus
extern "C" {
#endif

// The first member of each loader's own description of an image
typedef struct {
    _Atomic(uintptr_t) base; // 0 once unmapped
    size_t size;
    const char *path;
} jl_mapped_image_t;

// The image containing `addr`, or NULL. Safe in signal handlers and while another
// thread is suspended, as it takes no lock: images are never freed.
jl_mapped_image_t *jl_mapped_image_find(uintptr_t addr) JL_NOTSAFEPOINT;
void jl_mapped_image_add(jl_mapped_image_t *img) JL_NOTSAFEPOINT;

#ifdef __cplusplus
}
#endif

#endif
