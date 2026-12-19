#ifndef RENDER_CAIRO_BUFFER_H
#define RENDER_CAIRO_BUFFER_H

#include <wlr/types/wlr_buffer.h>
#include <cairo.h>

#include "cleanup.h"

HRT_DECLARE_CLEANUP(cairo_surface_t, cairo_surface_destroy);
HRT_DECLARE_CLEANUP(cairo_t, cairo_destroy);

struct hrt_cairo_buffer {
    struct wlr_buffer base;
    cairo_surface_t *surface;
};

struct hrt_cairo_buffer *hrt_cairo_buffer_create(int width, int height);

#endif
