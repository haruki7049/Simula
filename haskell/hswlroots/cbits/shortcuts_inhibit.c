/* The client side of keyboard-shortcuts-inhibit, which Simula speaks to the compositor
 * it runs under (the display of the window of the game), to keep it from taking the
 * keys and the mouse buttons for its own shortcuts.
 *
 * The display is the one the engine uses, and the engine reads it on a thread of its
 * own. The objects made here live on a queue of events of their own, so that no event
 * of ours is read by the engine and none of the engine's by us. */

#include <stdlib.h>
#include <string.h>

#include <wayland-client.h>

/* What wayland-scanner makes of the protocol (see SetupHooks.hs): the header of the
 * client, and the code, which is included here to have it in this file only */
#include "keyboard-shortcuts-inhibit-unstable-v1-client-protocol.h"
#include "keyboard-shortcuts-inhibit-unstable-v1-protocol.c"

#include "hswlroots.h"

struct hswlr_shortcuts {
	struct wl_display *display;
	struct wl_event_queue *queue;
	struct wl_seat *seat;
	struct zwp_keyboard_shortcuts_inhibit_manager_v1 *manager;
	struct zwp_keyboard_shortcuts_inhibitor_v1 *inhibitor;
	/* Whether the compositor has said that the inhibitor is in force, which it does
	 * while the surface has the focus */
	int active;
};

static void on_active(void *data, struct zwp_keyboard_shortcuts_inhibitor_v1 *inhibitor) {
	struct hswlr_shortcuts *s = data;
	(void)inhibitor;
	s->active = 1;
}

static void on_inactive(void *data, struct zwp_keyboard_shortcuts_inhibitor_v1 *inhibitor) {
	struct hswlr_shortcuts *s = data;
	(void)inhibitor;
	s->active = 0;
}

static const struct zwp_keyboard_shortcuts_inhibitor_v1_listener inhibitor_listener = {
	.active = on_active,
	.inactive = on_inactive,
};

static void on_global(void *data, struct wl_registry *registry, uint32_t name,
		const char *interface, uint32_t version) {
	struct hswlr_shortcuts *s = data;
	(void)version;
	if (strcmp(interface, wl_seat_interface.name) == 0 && s->seat == NULL) {
		s->seat = wl_registry_bind(registry, name, &wl_seat_interface, 1);
	} else if (strcmp(interface, zwp_keyboard_shortcuts_inhibit_manager_v1_interface.name) == 0) {
		s->manager = wl_registry_bind(registry, name,
			&zwp_keyboard_shortcuts_inhibit_manager_v1_interface, 1);
	}
}

static void on_global_remove(void *data, struct wl_registry *registry, uint32_t name) {
	(void)data;
	(void)registry;
	(void)name;
}

static const struct wl_registry_listener registry_listener = {
	.global = on_global,
	.global_remove = on_global_remove,
};

/* Looks for the manager of inhibitors and a seat on the display. NULL if the compositor
 * does not have the protocol, or there is no seat. */
struct hswlr_shortcuts *hswlr_shortcuts_new(struct wl_display *display) {
	struct hswlr_shortcuts *s = calloc(1, sizeof(*s));
	if (s == NULL) {
		return NULL;
	}
	s->display = display;
	s->queue = wl_display_create_queue(display);
	struct wl_display *wrapper = wl_proxy_create_wrapper(display);
	if (s->queue == NULL || wrapper == NULL) {
		goto fail;
	}
	wl_proxy_set_queue((struct wl_proxy *)wrapper, s->queue);
	struct wl_registry *registry = wl_display_get_registry(wrapper);
	wl_proxy_wrapper_destroy(wrapper);
	if (registry == NULL) {
		goto fail;
	}
	wl_registry_add_listener(registry, &registry_listener, s);
	/* The globals come with the first round trip */
	wl_display_roundtrip_queue(display, s->queue);
	wl_registry_destroy(registry);
	if (s->seat == NULL || s->manager == NULL) {
		goto fail;
	}
	return s;
fail:
	if (s->manager != NULL) {
		zwp_keyboard_shortcuts_inhibit_manager_v1_destroy(s->manager);
	}
	if (s->seat != NULL) {
		wl_seat_destroy(s->seat);
	}
	if (s->queue != NULL) {
		wl_event_queue_destroy(s->queue);
	}
	free(s);
	return NULL;
}

/* Asks the compositor to leave the keys to the surface while it has the focus.
 * Returns whether the compositor has put the inhibitor in force by the time it has
 * heard of the request. */
int hswlr_shortcuts_inhibit(struct hswlr_shortcuts *s, struct wl_surface *surface) {
	if (s->inhibitor == NULL) {
		s->inhibitor = zwp_keyboard_shortcuts_inhibit_manager_v1_inhibit_shortcuts(
			s->manager, surface, s->seat);
		zwp_keyboard_shortcuts_inhibitor_v1_add_listener(s->inhibitor, &inhibitor_listener, s);
	}
	/* The answer comes with a round trip */
	wl_display_roundtrip_queue(s->display, s->queue);
	return s->active;
}

/* Gives the shortcuts back to the compositor. */
void hswlr_shortcuts_release(struct hswlr_shortcuts *s) {
	if (s->inhibitor == NULL) {
		return;
	}
	zwp_keyboard_shortcuts_inhibitor_v1_destroy(s->inhibitor);
	s->inhibitor = NULL;
	s->active = 0;
	wl_display_flush(s->display);
}
