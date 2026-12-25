/* easel: paint a list of shapes for Emacs, with cairo.

   easel--paint (CANVAS WIDTH HEIGHT SHAPES) paints into a canvas image,
   easel--ppm (FILE WIDTH HEIGHT SHAPES) writes the picture into a PPM file.
   SHAPES is a vector: an operation, its numbers, the next operation
   and so on.  Lengths
   are whole quarters of a pixel, colours 0xAARRGGBB.  easel.el describes the
   operations and draws the same vector as SVG where this module is missing.

   It runs inside the Emacs one works in: every number is checked and bounded
   before cairo sees it, and nothing is kept between two calls but the font
   machinery and the memory for one picture.  */

#define _GNU_SOURCE
#include <emacs-module.h>
#include <errno.h>
#include <fcntl.h>
#include <pango/pangocairo.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

int plugin_is_GPL_compatible;

enum { OP_RECT = 1, OP_LINE, OP_DASH, OP_CIRCLE, OP_RING, OP_TEXT, OP_TRIANGLE };

/* How many numbers follow each operation (a text's string comes after).  */
static const int op_size[] = { 0, 6, 6, 6, 4, 5, 6, 7 };

#define MAX_SIDE 16384
#define MAX_TEXT 4096
#define FAR 1000000

static PangoContext *text_context;

static bool
failed (emacs_env *env)
{
  return env->non_local_exit_check (env) != emacs_funcall_exit_return;
}

static emacs_value
fail (emacs_env *env, const char *why)
{
  if (!failed (env))
    {
      emacs_value text = env->make_string (env, why, (ptrdiff_t) strlen (why));
      emacs_value list = env->intern (env, "list");
      emacs_value data = env->funcall (env, list, 1, &text);
      env->non_local_exit_signal (env, env->intern (env, "error"), data);
    }
  return env->intern (env, "nil");
}

/* Whole quarters to pixels, kept where cairo's fixed numbers still work.  */
static double
length (intmax_t n)
{
  if (n > FAR) n = FAR;
  if (n < -FAR) n = -FAR;
  return (double) n / 4;
}

static void
colour (cairo_t *cr, intmax_t c)
{
  cairo_set_source_rgba (cr, ((c >> 16) & 255) / 255.0, ((c >> 8) & 255) / 255.0,
                         (c & 255) / 255.0, ((c >> 24) & 255) / 255.0);
}

static void
rounded (cairo_t *cr, double x, double y, double w, double h, double r)
{
  if (r <= 0 || w <= 2 * r || h <= 2 * r)
    {
      cairo_rectangle (cr, x, y, w, h);
      return;
    }
  cairo_new_sub_path (cr);
  cairo_arc (cr, x + w - r, y + r, r, -G_PI / 2, 0);
  cairo_arc (cr, x + w - r, y + h - r, r, 0, G_PI / 2);
  cairo_arc (cr, x + r, y + h - r, r, G_PI / 2, G_PI);
  cairo_arc (cr, x + r, y + r, r, G_PI, 3 * G_PI / 2);
  cairo_close_path (cr);
}

/* N: x, y (the middle of the text's height), size, colour, style (1: middled
   at x, 2: bold, 4: with a halo), the halo's colour.  */
static void
text (cairo_t *cr, const intmax_t *n, const char *string)
{
  double size = length (n[2]);
  if (size < 1 || size > 400 || !g_utf8_validate (string, -1, NULL))
    return;
  if (!text_context)
    {
      text_context = pango_font_map_create_context (pango_cairo_font_map_get_default ());
      if (!text_context)
        return;
    }
  pango_cairo_update_context (cr, text_context);
  PangoLayout *layout = pango_layout_new (text_context);
  PangoFontDescription *font = pango_font_description_new ();
  pango_font_description_set_family_static (font, "sans-serif");
  pango_font_description_set_absolute_size (font, size * PANGO_SCALE);
  if (n[4] & 2)
    pango_font_description_set_weight (font, PANGO_WEIGHT_BOLD);
  pango_layout_set_font_description (layout, font);
  pango_layout_set_single_paragraph_mode (layout, TRUE);
  pango_layout_set_text (layout, string, -1);
  int w, h;
  pango_layout_get_pixel_size (layout, &w, &h);
  cairo_move_to (cr, length (n[0]) - ((n[4] & 1) ? w / 2.0 : 0), length (n[1]) - h / 2.0);
  if (n[4] & 4)
    {
      /* The text itself, shifted: its outline stroked takes fifteen times as
         long.  */
      static const double off[4][2] = { { -1.25, -1 }, { 1.25, -1 }, { -1.25, 1 }, { 1.25, 1 } };
      double x, y;
      cairo_get_current_point (cr, &x, &y);
      colour (cr, n[5]);
      for (int k = 0; k < 4; k++)
        {
          cairo_move_to (cr, x + off[k][0], y + off[k][1]);
          pango_cairo_show_layout (cr, layout);
        }
      cairo_move_to (cr, x, y);
    }
  colour (cr, n[3]);
  pango_cairo_show_layout (cr, layout);
  cairo_new_path (cr);
  pango_font_description_free (font);
  g_object_unref (layout);
}

static void
shape (cairo_t *cr, int op, const intmax_t *n)
{
  switch (op)
    {
    case OP_RECT:
      rounded (cr, length (n[0]), length (n[1]), length (n[2]), length (n[3]), length (n[4]));
      colour (cr, n[5]);
      cairo_fill (cr);
      break;
    case OP_LINE:
    case OP_DASH:
      if (op == OP_DASH)
        cairo_set_dash (cr, (double[]) { 4, 4 }, 2, 0);
      cairo_move_to (cr, length (n[0]), length (n[1]));
      cairo_line_to (cr, length (n[2]), length (n[3]));
      cairo_set_line_width (cr, length (n[4]));
      colour (cr, n[5]);
      cairo_stroke (cr);
      if (op == OP_DASH)
        cairo_set_dash (cr, NULL, 0, 0);
      break;
    case OP_CIRCLE:
    case OP_RING:
      cairo_new_sub_path (cr);
      cairo_arc (cr, length (n[0]), length (n[1]), n[2] > 0 ? length (n[2]) : 0, 0, 2 * G_PI);
      if (op == OP_CIRCLE)
        {
          colour (cr, n[3]);
          cairo_fill (cr);
        }
      else
        {
          cairo_set_line_width (cr, length (n[3]));
          colour (cr, n[4]);
          cairo_stroke (cr);
        }
      break;
    case OP_TRIANGLE:
      cairo_move_to (cr, length (n[0]), length (n[1]));
      cairo_line_to (cr, length (n[2]), length (n[3]));
      cairo_line_to (cr, length (n[4]), length (n[5]));
      cairo_close_path (cr);
      colour (cr, n[6]);
      cairo_fill (cr);
      break;
    }
}

/* Paint SHAPES into PIXELS, W x H of them.  Return what went wrong, or NULL.  */
static const char *
paint_all (emacs_env *env, uint32_t *pixels, intmax_t w, intmax_t h, emacs_value shapes)
{
  ptrdiff_t end = env->vec_size (env, shapes);
  if (failed (env))
    return "easel: the shapes are a vector";
  cairo_surface_t *surface
    = cairo_image_surface_create_for_data ((unsigned char *) pixels, CAIRO_FORMAT_ARGB32,
                                           (int) w, (int) h, (int) w * 4);
  cairo_t *cr = cairo_create (surface);
  const char *why = NULL;
  cairo_set_line_cap (cr, CAIRO_LINE_CAP_ROUND);
  for (ptrdiff_t i = 0; i < end && !why;)
    {
      intmax_t op = env->extract_integer (env, env->vec_get (env, shapes, i++));
      if (failed (env) || op < OP_RECT || op > OP_TRIANGLE)
        {
          why = "easel: no such shape";
          break;
        }
      int size = op_size[op];
      if (end - i < size + (op == OP_TEXT))
        {
          why = "easel: a shape is cut off";
          break;
        }
      intmax_t n[8];
      for (int j = 0; j < size; j++)
        n[j] = env->extract_integer (env, env->vec_get (env, shapes, i++));
      if (failed (env))
        why = "easel: a shape needs whole numbers";
      else if (op == OP_TEXT)
        {
          char string[MAX_TEXT];
          ptrdiff_t bytes = sizeof string;
          if (env->copy_string_contents (env, env->vec_get (env, shapes, i++), string, &bytes)
              && !failed (env))
            text (cr, n, string);
          else
            why = "easel: a text is no string, or too long";
        }
      else
        shape (cr, (int) op, n);
    }
  if (!why && cairo_status (cr) != CAIRO_STATUS_SUCCESS)
    why = cairo_status_to_string (cairo_status (cr));
  cairo_destroy (cr);
  cairo_surface_finish (surface);
  cairo_surface_destroy (surface);
  return why;
}

/* Take W and H from Lisp; false when they make no picture.  */
static bool
sides (emacs_env *env, emacs_value *args, intmax_t *w, intmax_t *h)
{
  *w = env->extract_integer (env, args[0]);
  *h = env->extract_integer (env, args[1]);
  return !failed (env) && *w >= 1 && *h >= 1 && *w <= MAX_SIDE && *h <= MAX_SIDE;
}

#ifdef EASEL_CANVAS
static emacs_value
paint (emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
{
  (void) nargs;
  (void) data;
  intmax_t w, h;
  if (!sides (env, args + 1, &w, &h))
    return fail (env, "easel: a picture needs a sensible size");
  uint32_t *pixels = env->canvas_data (env, args[0]);
  if (failed (env) || !pixels)
    return fail (env, "easel: not a canvas");
  const char *why = paint_all (env, pixels, w, h, args[3]);
  return why ? fail (env, why) : env->intern (env, "t");
}
#endif

/* Write SIZE bytes of TEXT into the file NAME, for the user's eyes only.  */
static bool
write_file (const char *name, const char *text, size_t size)
{
  int file = open (name, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC | O_NOFOLLOW, 0600);
  if (file < 0)
    return false;
  while (size > 0)
    {
      ssize_t n = write (file, text, size);
      if (n < 0 && errno == EINTR)
        continue;
      if (n <= 0)
        break;
      text += n;
      size -= (size_t) n;
    }
  return close (file) == 0 && size == 0;
}

static emacs_value
ppm (emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
{
  (void) nargs;
  (void) data;
  intmax_t w, h;
  if (!sides (env, args + 1, &w, &h))
    return fail (env, "easel: a picture needs a sensible size");
  char name[4096];
  ptrdiff_t bytes = sizeof name;
  if (!env->copy_string_contents (env, args[0], name, &bytes) || failed (env))
    return fail (env, "easel: the file's name is no string, or too long");
  /* Kept for the next frame: fresh memory costs as much as painting.  */
  static uint32_t *pixels;
  static char *text;
  static size_t room;
  size_t count = (size_t) w * (size_t) h;
  if (count > room)
    {
      free (pixels);
      free (text);
      pixels = malloc (count * 4);
      text = malloc (count * 3 + 64);
      room = pixels && text ? count : 0;
      if (!room)
        {
          free (pixels);
          free (text);
          pixels = NULL;
          text = NULL;
          return fail (env, "easel: no memory for the picture");
        }
    }
  memset (pixels, 0, count * 4);
  const char *why = paint_all (env, pixels, w, h, args[3]);
  if (!why)
    {
      int head = snprintf (text, 64, "P6\n%d %d\n255\n", (int) w, (int) h);
      unsigned char *out = (unsigned char *) text + head;
      for (size_t i = 0; i < count; i++, out += 3)
        {
          uint32_t p = pixels[i];
          out[0] = (unsigned char) (p >> 16);
          out[1] = (unsigned char) (p >> 8);
          out[2] = (unsigned char) p;
        }
      if (!write_file (name, text, count * 3 + (size_t) head))
        why = "easel: the picture can't be written";
    }
  return why ? fail (env, why) : env->intern (env, "t");
}

static void
define (emacs_env *env, const char *name, ptrdiff_t arity,
        emacs_value (*function) (emacs_env *, ptrdiff_t, emacs_value *, void *), const char *doc)
{
  env->funcall (env, env->intern (env, "defalias"), 2,
                (emacs_value[]) { env->intern (env, name),
                                  env->make_function (env, arity, arity, function, doc, NULL) });
}

int
emacs_module_init (struct emacs_runtime *runtime)
{
  if (runtime->size < (ptrdiff_t) sizeof *runtime)
    return 1;
  emacs_env *env = runtime->get_environment (runtime);
  /* An older Emacs than it was built for.  */
  if (env->size < (ptrdiff_t) sizeof *env)
    return 2;
#ifdef EASEL_CANVAS
  define (env, "easel--paint", 4, paint,
          "Paint SHAPES into CANVAS, WIDTH x HEIGHT pixels.\n\n"
          "(fn CANVAS WIDTH HEIGHT SHAPES)");
#endif
  define (env, "easel--ppm", 4, ppm,
          "Paint SHAPES, WIDTH x HEIGHT pixels, into the PPM file FILE.\n\n"
          "(fn FILE WIDTH HEIGHT SHAPES)");
  env->funcall (env, env->intern (env, "provide"), 1,
                (emacs_value[]) { env->intern (env, "easel-module") });
  return 0;
}
