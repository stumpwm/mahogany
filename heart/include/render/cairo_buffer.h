#ifndef RENDER_CAIRO_BUFFER_H
#define RENDER_CAIRO_BUFFER_H

#include <wlr/types/wlr_buffer.h>
#include <cairo.h>

struct hrt_cairo_buffer {
    struct wlr_buffer base;
    cairo_surface_t *surface;
};

/**
 * Create a buffer for drawing with cairo with the specific dimensions.
 * Once you are done with the buffer, call `wlr_buffer_drop` on the
 * the wlr_buffer. It is reference counted, so will survive until other objects
 * that need it are done with it.
 */
struct hrt_cairo_buffer *hrt_cairo_buffer_create(int width, int height);

#endif
