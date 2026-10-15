#include "hrt/hrt_output.h"
#include "session_lock_impl.h"
#include <assert.h>
#include <stdlib.h>

#include <hrt/hrt_scene.h>
#include <hrt/hrt_server.h>
#include <hrt/hrt_session_lock.h>
#include <seat_impl.h>
#include <scene_impl.h>

#include <wayland-server-core.h>
#include <wayland-util.h>
#include <wlr/types/wlr_session_lock_v1.h>
#include <wlr/types/wlr_scene.h>
#include <wlr/util/log.h>

struct hrt_session_lock {
    struct hrt_server *server;
    struct wlr_scene_tree *tree;
    bool abandoned;

    struct wl_list outputs; // hrt_session_lock_output

    struct {
        struct wl_listener new_surface;
        struct wl_listener unlock;
        struct wl_listener destroy;
        struct wl_listener scene_tree_destroy;
    } events;
};

struct hrt_session_lock_output {
    struct hrt_session_lock *lock;
    struct hrt_output *output;
    struct wlr_scene_tree *tree;
    struct wlr_scene_rect *background;

    struct wlr_session_lock_surface_v1 *surface;

    struct {
        struct wl_listener scene_tree_destroy;
        // invalid if surface is null:
        struct wl_listener surface_map;
        struct wl_listener surface_destroy;
    } events;

    struct wl_list link;
};

static void handle_surface_map(struct wl_listener *listener, void *data) {
    struct hrt_session_lock_output *lock_output =
        wl_container_of(listener, lock_output, events.surface_map);
    // TODO: We need to do something with the focus here:
    //  do we want to let the lisp frontend handle this? It would have more information
    //  on things like the currently focused output.
    struct hrt_seat *seat = &lock_output->lock->server->seat;
    // The focus was cleared when the session was locked; only change focus
    // if we haven't found something to focus on:
    if (!hrt_seat_keyboard_has_focus(seat)) {
        hrt_seat_keyboard_focus_surface(seat, lock_output->surface->surface);
    }
}

/**
 * Find a lock surface to focus that isn't the given lock_output.
 */
static void
lock_output_move_focus(struct hrt_session_lock_output *lock_output) {
    struct hrt_seat *seat = &lock_output->lock->server->seat;

    if (lock_output->surface &&
        hrt_seat_keyboard_focuses_surface(seat,
                                          lock_output->surface->surface)) {
        struct hrt_session_lock_output *pos;
        bool found = false;
        wl_list_for_each(pos, &lock_output->lock->outputs, link) {
            if (pos->surface) {
                hrt_seat_keyboard_focus_surface(seat, pos->surface->surface);
                found = true;
                break;
            }
        }
        if (!found) {
            hrt_seat_keyboard_focus_surface_clear(
                seat, lock_output->surface->surface);
        }
    }
}

static void session_lock_output_surface_destroy(
    struct hrt_session_lock_output *lock_output) {

    if (lock_output->surface) {
        lock_output_move_focus(lock_output);

        wl_list_remove(&lock_output->events.surface_destroy.link);
        wl_list_remove(&lock_output->events.surface_map.link);

        lock_output->surface = nullptr;
    }
}

static void handle_surface_destroy(struct wl_listener *listener, void *data) {
    wlr_log(WLR_DEBUG, "Lock surface destroyed");
    struct hrt_session_lock_output *lock_output =
        wl_container_of(listener, lock_output, events.surface_destroy);
    session_lock_output_surface_destroy(lock_output);
}

static void handle_new_surface(struct wl_listener *listener, void *data) {
    struct hrt_session_lock *lock =
        wl_container_of(listener, lock, events.new_surface);
    struct wlr_session_lock_surface_v1 *surface = data;
    wlr_log(WLR_DEBUG, "New lock surface for output %s", surface->output->name);

    struct hrt_session_lock_output *lock_output = nullptr;
    struct hrt_session_lock_output *pos;
    wl_list_for_each(pos, &lock->outputs, link) {
        if (pos->output->wlr_output == surface->output) {
            lock_output = pos;
            break;
        }
    }
    if (!lock_output) {
        wlr_log(WLR_ERROR, "Lock surface with no session_lock_output: %s",
                surface->output->name);
        return;
    }
    if (lock_output->surface) {
        wlr_log(WLR_ERROR, "Lock output already has surface");
        return;
    }
    lock_output->surface = surface;
    wlr_scene_subsurface_tree_create(lock_output->tree, surface->surface);

    lock_output->events.surface_destroy.notify = handle_surface_destroy;
    wl_signal_add(&surface->events.destroy,
                  &lock_output->events.surface_destroy);
    lock_output->events.surface_map.notify = handle_surface_map;
    wl_signal_add(&surface->surface->events.map,
                  &lock_output->events.surface_map);

    int width, height;
    hrt_output_resolution(lock_output->output, &width, &height);
    wlr_session_lock_surface_v1_configure(surface, width, height);

    // TODO: It would simplify some logic to notify the lisp side about the
    //  lock surface, as it could manage handling the button events; right now,
    //  there is special handling in the C cursor code when the compositor is locked.
}

static void
session_lock_output_destroy(struct hrt_session_lock_output *lock_output) {
    wl_list_remove(&lock_output->link);

    hrt_scene_output_set_normal_enabled(lock_output->output->scene, true);
    session_lock_output_surface_destroy(lock_output);

    // this will destroy the background too:
    if (lock_output->tree) {
        wlr_scene_node_destroy(&lock_output->tree->node);
    }

    free(lock_output);
}

static void
session_lock_output_abandon(struct hrt_session_lock_output *lock_output) {
    const float color[4] = {
        1.0f,
        0,
        0,
        1.0f,
    };
    wlr_scene_rect_set_color(lock_output->background, color);
}

static void session_lock_output_scene_tree_destroy(struct wl_listener *listener,
                                                   void *data) {
    struct hrt_session_lock_output *lock_output =
        wl_container_of(listener, lock_output, events.scene_tree_destroy);
    lock_output->background = nullptr;
    wl_list_remove(&lock_output->events.scene_tree_destroy.link);
}

static struct hrt_session_lock_output *
session_lock_output_create(struct hrt_session_lock *lock,
                           struct hrt_output *output) {
    struct hrt_session_lock_output *lock_output =
        calloc(1, sizeof(*lock_output));

    lock_output->output = output;
    lock_output->lock   = lock;

    int width, height;
    hrt_output_resolution(output, &width, &height);

    lock_output->tree = wlr_scene_tree_create(lock->tree);

    if (output->layout) {
        int x, y;
        hrt_output_position(output, &x, &y);
        wlr_scene_node_set_enabled(&lock_output->tree->node, true);
        wlr_scene_node_set_position(&lock_output->tree->node, x, y);
    } else {
        wlr_scene_node_set_enabled(&lock_output->tree->node, false);
    }

    const float color[4] = {0, 0, 0, 1};
    lock_output->background =
        wlr_scene_rect_create(lock_output->tree, width, height, color);

    lock_output->events.scene_tree_destroy.notify =
        session_lock_output_scene_tree_destroy;
    wl_signal_add(&lock_output->background->node.events.destroy,
                  &lock_output->events.scene_tree_destroy);

    wl_list_insert(&lock->outputs, &lock_output->link);

    hrt_scene_output_set_normal_enabled(output->scene, false);

    return lock_output;
}

static void
session_lock_output_place(struct hrt_session_lock_output *lock_output,
                          struct hrt_output *output) {
    // Before doing anything, check if the output is placed in the layout;
    //  we can't rely on the output's enabled property until it gets
    //  its initial configuration.
    if (lock_output->output->layout) {
        int x, y, width, height;
        hrt_output_resolution(output, &width, &height);
        hrt_output_position(output, &x, &y);

        wlr_scene_node_set_position(&lock_output->tree->node, x, y);
        wlr_scene_rect_set_size(lock_output->background, width, height);

        if (lock_output->surface) {
            wlr_session_lock_surface_v1_configure(lock_output->surface, width,
                                                  height);
        }
    }
}

static void
session_lock_output_enable(struct hrt_session_lock_output *lock_output) {
    wlr_scene_node_set_enabled(&lock_output->tree->node, true);
}

static void
session_lock_output_disable(struct hrt_session_lock_output *lock_output) {
    wlr_scene_node_set_enabled(&lock_output->tree->node, false);
    lock_output_move_focus(lock_output);
}

void session_lock_arrange(struct hrt_server *server) {
    if (!server->session_lock) {
        return;
    }
    struct hrt_session_lock const *lock = server->session_lock;
    struct hrt_session_lock_output *lock_output;
    wl_list_for_each(lock_output, &lock->outputs, link) {
        if (lock_output->output->wlr_output->enabled) {
            session_lock_output_enable(lock_output);
            session_lock_output_place(lock_output, lock_output->output);
        } else {
            session_lock_output_disable(lock_output);
            lock_output_move_focus(lock_output);
        }
    }
}

void session_lock_output_arrange(struct hrt_server *server,
                                 struct hrt_output *output) {
    if (!server->session_lock) {
        return;
    }
    struct hrt_session_lock const *lock = server->session_lock;
    struct hrt_session_lock_output *lock_output;
    wl_list_for_each(lock_output, &lock->outputs, link) {
        if (lock_output->output == output) {
            session_lock_output_place(lock_output, output);
            break;
        }
    }
}

void session_lock_output_remove(struct hrt_server *server,
                                struct hrt_output *output) {
    if (!server->session_lock) {
        return;
    }
    struct hrt_session_lock_output *lock_output;
    wl_list_for_each(lock_output, &server->session_lock->outputs, link) {
        if (output == lock_output->output) {
            session_lock_output_destroy(lock_output);
            return;
        }
    }
    assert(false); // there should always be an associated lock output
}

static void handle_lock_abandon(struct wl_listener *listener, void *data) {
    struct hrt_session_lock *lock =
        wl_container_of(listener, lock, events.destroy);
    wlr_log(WLR_DEBUG, "Lock abandoned");

    lock->abandoned = true;

    struct hrt_session_lock_output *lock_output;
    wl_list_for_each(lock_output, &lock->outputs, link) {
        session_lock_output_abandon(lock_output);
    }

    wl_list_remove(&lock->events.destroy.link);
    wl_list_remove(&lock->events.new_surface.link);
    wl_list_remove(&lock->events.unlock.link);
}

static void handle_lock_scene_tree_destroy(struct wl_listener *listener,
                                           void *data) {
    struct hrt_session_lock *lock =
        wl_container_of(listener, lock, events.scene_tree_destroy);
    lock->tree = nullptr;
    wl_list_remove(&lock->events.scene_tree_destroy.link);
}

static void hrt_session_lock_destroy(struct hrt_session_lock *lock) {
    struct hrt_session_lock_output *output, *tmp;
    wl_list_for_each_safe(output, tmp, &lock->outputs, link) {
        session_lock_output_destroy(output);
    }

    if (lock->tree) {
        wlr_scene_node_destroy(&lock->tree->node);
    }

    // If a lock is abandoned, these have already been removed:
    if (!lock->abandoned) {
        wl_list_remove(&lock->events.destroy.link);
        wl_list_remove(&lock->events.new_surface.link);
        wl_list_remove(&lock->events.unlock.link);
    }

    free(lock);

    // TODO: We need to do something with the focus here:
}

static void handle_unlock(struct wl_listener *listener, void *data) {
    wlr_log(WLR_INFO, "Session unlocked");
    struct hrt_session_lock *lock =
        wl_container_of(listener, lock, events.unlock);

    struct hrt_server *server = lock->server;
    hrt_session_lock_destroy(lock);
    server->session_lock = nullptr;

    // This needs to be the last call in this method:
    server->lock_callbacks->session_unlocked();
}

bool hrt_session_locked(struct hrt_server *server) {
    return server->session_lock != nullptr;
}

static struct hrt_session_lock *
hrt_session_lock_create(struct hrt_server *server,
                        struct wlr_session_lock_v1 *lock_request) {
    struct hrt_session_lock *lock = calloc(1, sizeof(*lock));
    if (!lock) {
        wlr_log(WLR_ERROR,
                "Failed to allocate hrt_session lock; not locking session.");
        wlr_session_lock_v1_destroy(lock_request);
        return nullptr;
    }

    lock->server = server;

    lock->tree = wlr_scene_tree_create(server->scene_root->lock);
    if (!lock->tree) {
        wlr_log(WLR_ERROR,
                "Failed to allocate scene tree for hrt_session_lock; not "
                "locking session");
        free(lock);
        wlr_session_lock_v1_destroy(lock_request);
        return nullptr;
    }
    // Due to how the shutdown sequence works, if the server closes while there is a lock,
    // the scene tree gets destroyed before this object, so we need to clear out
    // our pointers to it when that happens:
    lock->events.scene_tree_destroy.notify = handle_lock_scene_tree_destroy;
    wl_signal_add(&lock->tree->node.events.destroy,
                  &lock->events.scene_tree_destroy);

    lock->events.unlock.notify = handle_unlock;
    wl_signal_add(&lock_request->events.unlock, &lock->events.unlock);
    lock->events.destroy.notify = handle_lock_abandon;
    wl_signal_add(&lock_request->events.destroy, &lock->events.destroy);
    lock->events.new_surface.notify = handle_new_surface;
    wl_signal_add(&lock_request->events.new_surface, &lock->events.new_surface);

    wl_list_init(&lock->outputs);

    struct wlr_output_layout_output *output;
    wl_list_for_each(output, &server->output_layout->outputs, link) {
        struct wlr_output *wlr_output = output->output;
        struct hrt_output *hrt_output = wlr_output->data;

        session_lock_output_create(lock, hrt_output);
    }

    return lock;
}

static void handle_session_lock_manager_destroy(struct wl_listener *listener,
                                                void *data) {
    struct hrt_server *server = wl_container_of(
        listener, server, destroy_listener.session_lock_manager);

    if (server->session_lock) {
        hrt_session_lock_destroy(server->session_lock);
    }

    wl_list_remove(&server->destroy_listener.session_lock_manager.link);
    wl_list_remove(&server->session_lock_new.link);

    server->session_lock_manager = nullptr;
    server->lock_callbacks       = nullptr;
}

static void handle_session_lock_manager_new_lock(struct wl_listener *listener,
                                                 void *data) {
    struct wlr_session_lock_v1 *lock_request = data;
    struct hrt_server *server =
        wl_container_of(listener, server, session_lock_new);

    if (server->session_lock) {
        if (server->session_lock->abandoned) {
            // Do we actually want to destroy this, or just
            // reassign the wlr_session_lock_v1 object?
            hrt_session_lock_destroy(server->session_lock);
        } else {
            wlr_log(WLR_DEBUG,
                    "Rejecting session lock: session already locked");
            wlr_session_lock_v1_destroy(lock_request);
            return;
        }
    }

    struct hrt_session_lock *lock =
        hrt_session_lock_create(server, lock_request);
    server->session_lock = lock;
    wlr_session_lock_v1_send_locked(lock_request);

    hrt_seat_clear_focus(&server->seat);

    server->lock_callbacks->session_locked();
}

void session_lock_output_add(struct hrt_server *server,
                             struct hrt_output *output) {
    if (server->session_lock) {
        session_lock_output_create(server->session_lock, output);
    }
}

static void
hrt_check_lock_callbacks(struct hrt_session_lock_callbacks *callbacks) {
    assert(callbacks->session_locked != nullptr);
    assert(callbacks->session_unlocked != nullptr);
}

bool hrt_session_lock_manager_init(
    struct hrt_server *server, struct hrt_session_lock_callbacks *callbacks) {
    hrt_check_lock_callbacks(callbacks);
    server->lock_callbacks = callbacks;

    struct wlr_session_lock_manager_v1 *manager =
        wlr_session_lock_manager_v1_create(server->wl_display);
    if (!manager) {
        wlr_log(WLR_ERROR, "Failed to allocate wlr_session_lock_manager_v1");
        return false;
    }
    server->session_lock_manager = manager;

    server->destroy_listener.session_lock_manager.notify =
        handle_session_lock_manager_destroy;
    wl_signal_add(&manager->events.destroy,
                  &server->destroy_listener.session_lock_manager);

    server->session_lock_new.notify = handle_session_lock_manager_new_lock;
    wl_signal_add(&manager->events.new_lock, &server->session_lock_new);

    return true;
}
