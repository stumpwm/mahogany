#include "hrt/hrt_scene.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <wlr/util/log.h>
#include <hrt/hrt_server.h>
#include <hrt/hrt_output.h>
#include <hrt/hrt_input.h>
#include <hrt/hrt_view.h>
#include <hrt/hrt_message.h>

struct example_output {
    struct hrt_output *output;
    struct wl_list link;
};

struct example_server {
    struct hrt_server server;
    struct hrt_scene_group *group;
    struct wl_list outputs;
    struct example_output *current_output;
    int message_counter;
    enum window_gravity message_gravity;
};

static struct example_server server = {0};

static struct wl_list *next_output() {
    struct wl_list *next = server.current_output->link.next;
    if (next == &server.outputs)
        next = server.outputs.next;
    return next;
}

static void cursor_button_callback(struct hrt_seat *seat,
                                   struct wlr_pointer_button_event *event) {
    puts("Cursor callback called");
}

static void cursor_wheel_callback(struct hrt_seat *seat,
                                  struct wlr_pointer_axis_event *event) {
    puts("Cursor callback called");
}

static void output_added_callback(struct hrt_output *output) {
    printf("Output added callback called, scale=%f\n",
           output->wlr_output->scale);
    hrt_output_configure(output, nullptr);

    struct example_output *o = calloc(1, sizeof(*o));
    o->output                = output;
    wl_list_insert(&server.outputs, &o->link);
    server.current_output = o;
}

static void output_removed_callback(struct hrt_output *output) {
    puts("Output removed callback called");
    struct example_output *o = NULL, *tmp;

    wl_list_for_each_safe(o, tmp, &server.outputs, link) {
        if (o->output == output) {
            if (o == server.current_output) {
                server.current_output = (wl_list_length(&server.outputs) > 1) ?
                    wl_container_of(next_output(), server.current_output,
                                    link) :
                    NULL;
            }
            wl_list_remove(&o->link);
            free(o);
            break;
        }
    }
}

static void new_view_callback(struct hrt_view *view) {
    puts("New view callback called!");
}

static void view_mapped(struct hrt_view *view) {
    puts("View Mapped");
}

static void view_unmapped(struct hrt_view *view) {
    puts("View unmapped");
}

static struct hrt_output *view_get_output(struct hrt_view *view) {
    puts("veiw output requested");
    if (server.current_output) {
        return server.current_output->output;
    } else {
        return nullptr;
    }
}

static void view_size_changed(struct hrt_view *view) {
    puts("View size changed");
}

static void view_callback(struct hrt_view *view) {
    puts("Generic callback called");
}

static bool view_fullscreen_callback(struct hrt_view *view,
                                     struct hrt_output *output, bool set) {
    puts("Generic callback called");
    return false;
}

static void view_destroy_callback(struct hrt_view *view) {
    puts("View destroy callback called");
}

static const char *gravity_names[] = {"top right",   "top left", "bottom right",
                                      "bottom left", "right",    "left",
                                      "top",         "bottom",   "center"};

static struct hrt_message_theme theme = {
    .font                 = "monospace 15",
    .font_color           = {1, 1, 1, 1},
    .background_color     = {0, 0, 0, 1},
    .border_color         = {1, 1, 1, 1},
    .message_border_width = 1,
    .message_padding      = 5,
    .margin_x             = 15,
    .margin_y             = 15,
};

static void increment_message_properties() {
    server.message_counter++;
    server.message_gravity++;
    if (server.message_gravity > GRAVITY_MAX) {
        server.message_gravity = 0;
    }
}

static void show_message() {
    puts(" Showing message");
    char text[64];
    snprintf(text, sizeof(text) - 1, "test message %u\ngravity: %s",
             server.message_counter, gravity_names[server.message_gravity]);
    bool shown =
        hrt_toast_message(&server.server, server.current_output->output, text,
                          server.message_gravity, &theme, 5000);
    if (shown) {
        increment_message_properties();
    }
}

static void read_and_show_message() {
    char *line = nullptr;
    size_t len = 0;

    puts("Enter a message to display:\n");
    if (getline(&line, &len, stdin)) {
        bool shown =
            hrt_toast_message(&server.server, server.current_output->output,
                              line, server.message_gravity, &theme, 5000);
        if (shown) {
            increment_message_properties();
        }
    }
    free(line);
}

static bool keyboard_callback(struct hrt_seat *seat,
                              struct hrt_keypress_info *info) {
    puts("Keyboard callback called");
    printf("Modifiers: %d\n", info->modifiers);
    printf("Keys pressed:");
    for (size_t i = 0; i < info->keysyms_len; ++i) {
        if (info->keysyms[i] == XKB_KEY_Escape) {
            puts("Exiting due to escape pressed");
            hrt_server_stop(seat->server);
        }
        char buffer[20];
        xkb_keysym_get_name(info->keysyms[i], buffer, sizeof(buffer));
        printf(" %s", buffer);
        if (strcmp(buffer, "m") == 0 && server.current_output != NULL) {
            show_message();
        } else if (strcmp(buffer, "M") == 0 &&
                   server.current_output != nullptr) {
            read_and_show_message();
        } else if (strcmp(buffer, "o") == 0 &&
                   wl_list_length(&server.outputs) > 1) {
            server.current_output =
                wl_container_of(next_output(), server.current_output, link);
            printf("selected output %s\n",
                   server.current_output->output->wlr_output->name);
        }
    }
    puts("\n\n");
    return false;
}

static void layout_changed() {}

static const struct hrt_output_callbacks output_callbacks = {
    .output_added          = &output_added_callback,
    .output_removed        = &output_removed_callback,
    .output_layout_changed = &layout_changed,
};

static const struct hrt_seat_callbacks seat_callbacks = {
    .button_event            = &cursor_button_callback,
    .wheel_event             = &cursor_wheel_callback,
    .keyboard_keypress_event = &keyboard_callback,
};

static const struct hrt_view_callbacks view_callbacks = {
    .new_view           = &new_view_callback,
    .view_destroyed     = &view_destroy_callback,
    .view_size_changed  = &view_size_changed,
    .view_mapped        = &view_mapped,
    .view_unmapped      = &view_unmapped,
    .request_minimize   = &view_callback,
    .request_maximize   = &view_callback,
    .request_fullscreen = &view_fullscreen_callback,
    .get_view_output    = &view_get_output,
};

int main(int argc, char *argv[]) {
    wlr_log_init(WLR_DEBUG, NULL);

    wl_list_init(&server.outputs);

    if (!hrt_server_init(&server.server, &output_callbacks, &seat_callbacks,
                         &view_callbacks, NULL, WLR_DEBUG)) {
        return 1;
    }

    server.group = hrt_server_group_create(&server.server);

    hrt_server_start(&server.server);
    hrt_server_finish(&server.server);
    return 0;
}
