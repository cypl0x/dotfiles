/* vptr: a virtual pointer on the Wayland display named by WAYLAND_DISPLAY.
   vptr W H move X Y | click X Y [BUTTON] | scroll X Y STEPS | drag X Y X2 Y2
   Coordinates are absolute in a W x H output.  BUTTON: 1 left, 2 middle, 3 right. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#include <wayland-client.h>
#include "vp.h"

static struct zwlr_virtual_pointer_manager_v1 *manager;
static struct wl_seat *seat;

static void global(void *data, struct wl_registry *reg, uint32_t name,
                   const char *iface, uint32_t version) {
  (void)data; (void)version;
  if (!strcmp(iface, zwlr_virtual_pointer_manager_v1_interface.name))
    manager = wl_registry_bind(reg, name, &zwlr_virtual_pointer_manager_v1_interface, 1);
  else if (!strcmp(iface, wl_seat_interface.name) && !seat)
    seat = wl_registry_bind(reg, name, &wl_seat_interface, 1);
}
static void global_remove(void *d, struct wl_registry *r, uint32_t n) { (void)d; (void)r; (void)n; }
static const struct wl_registry_listener listener = { global, global_remove };

static uint32_t now(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return ts.tv_sec * 1000 + ts.tv_nsec / 1000000;
}

int main(int argc, char **argv) {
  if (argc < 6) { fprintf(stderr, "usage: vptr W H move|click|scroll|drag X Y [N | X2 Y2]\n"); return 2; }
  uint32_t w = atoi(argv[1]), h = atoi(argv[2]), x = atoi(argv[4]), y = atoi(argv[5]);
  int n = argc > 6 ? atoi(argv[6]) : 1;
  struct wl_display *dpy = wl_display_connect(NULL);
  if (!dpy) { fprintf(stderr, "no display\n"); return 1; }
  struct wl_registry *reg = wl_display_get_registry(dpy);
  wl_registry_add_listener(reg, &listener, NULL);
  wl_display_roundtrip(dpy);
  if (!manager) { fprintf(stderr, "no virtual pointer manager\n"); return 1; }
  struct zwlr_virtual_pointer_v1 *p =
    zwlr_virtual_pointer_manager_v1_create_virtual_pointer(manager, seat);
  zwlr_virtual_pointer_v1_motion_absolute(p, now(), x, y, w, h);
  zwlr_virtual_pointer_v1_frame(p);
  wl_display_roundtrip(dpy);
  usleep(80000);
  if (!strcmp(argv[3], "click")) {
    uint32_t button = n == 3 ? 0x111 : n == 2 ? 0x112 : 0x110;
    zwlr_virtual_pointer_v1_button(p, now(), button, WL_POINTER_BUTTON_STATE_PRESSED);
    zwlr_virtual_pointer_v1_frame(p);
    wl_display_roundtrip(dpy);
    usleep(60000);
    zwlr_virtual_pointer_v1_button(p, now(), button, WL_POINTER_BUTTON_STATE_RELEASED);
    zwlr_virtual_pointer_v1_frame(p);
  } else if (!strcmp(argv[3], "drag") && argc > 7) {
    /* In sixty steps, a second in all, as a hand does it; VPTR_DRAG_MS says
       another time, 60 for the tremble of a hand that only clicks. */
    int x2 = atoi(argv[6]), y2 = atoi(argv[7]);
    const char *ms = getenv("VPTR_DRAG_MS");
    useconds_t pause = (ms ? atoi(ms) : 1000) * 1000 / 60;
    zwlr_virtual_pointer_v1_button(p, now(), 0x110, WL_POINTER_BUTTON_STATE_PRESSED);
    zwlr_virtual_pointer_v1_frame(p);
    for (int i = 1; i <= 60; i++) {
      zwlr_virtual_pointer_v1_motion_absolute(p, now(), (int)x + (x2 - (int)x) * i / 60,
                                              (int)y + (y2 - (int)y) * i / 60, w, h);
      zwlr_virtual_pointer_v1_frame(p);
      wl_display_roundtrip(dpy);
      usleep(pause);
    }
    zwlr_virtual_pointer_v1_button(p, now(), 0x110, WL_POINTER_BUTTON_STATE_RELEASED);
    zwlr_virtual_pointer_v1_frame(p);
  } else if (!strcmp(argv[3], "scroll")) {
    zwlr_virtual_pointer_v1_axis_source(p, WL_POINTER_AXIS_SOURCE_WHEEL);
    zwlr_virtual_pointer_v1_axis_discrete(p, now(), WL_POINTER_AXIS_VERTICAL_SCROLL,
                                          wl_fixed_from_int(15 * n), n);
    zwlr_virtual_pointer_v1_frame(p);
  }
  wl_display_roundtrip(dpy);
  usleep(80000);
  /* A native menu closes when the mouse goes away: VPTR_HOLD seconds more. */
  const char *hold = getenv("VPTR_HOLD");
  if (hold) sleep(atoi(hold));
  zwlr_virtual_pointer_v1_destroy(p);
  wl_display_roundtrip(dpy);
  wl_display_disconnect(dpy);
  return 0;
}
