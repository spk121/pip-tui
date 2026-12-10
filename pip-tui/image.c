/* image.c -- PNG images drawn with sextant block characters

   An image is 8-bit RGB, three bytes a pixel, row by row, in a
   bytevector.  This extension loads one from a PNG, shrinks it, and
   matches it to block characters: each character cell shows 2 x 3
   pixels as a sextant character, U+1FB00 to U+1FB3B, in a foreground
   and a background colour from a palette of up to 256.

   For each cell, the pair of palette colours and the pattern of which
   pixel shows which are the ones with the least error: the sum, over
   the six pixels, of the square of the CIE76 distance (Euclidean, in
   CIELAB) between the pixel and the colour that shows it.  For a given
   pair of colours, the best pattern gives each pixel whichever colour
   of the two is nearer it, so searching every pair that way searches
   every pair and every pattern.  The search skips a pair, or a first
   colour, only once it cannot do better than the best found, so the
   result is the same as that of the whole search.  */

#include <libguile.h>
#include <png.h>
#include <math.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <float.h>
#include "visibility.h"

PIP_API void pip_image_init (void);

/* ---------------------------------------------------------------- */
/* Colour */

static float srgb_to_linear_table[256];

static void
init_tables (void)
{
  for (int i = 0; i < 256; i++)
    {
      double c = i / 255.0;
      srgb_to_linear_table[i] =
        c <= 0.04045 ? c / 12.92 : pow ((c + 0.055) / 1.055, 2.4);
    }
}

static uint8_t
linear_to_srgb (double c)
{
  if (c <= 0.0)
    return 0;
  if (c >= 1.0)
    return 255;
  double s = c <= 0.0031308 ? c * 12.92 : 1.055 * pow (c, 1 / 2.4) - 0.055;
  return (uint8_t) lround (s * 255.0);
}

static double
lab_f (double t)
{
  return t > 216.0 / 24389.0 ? cbrt (t) : (24389.0 / 27.0 * t + 16.0) / 116.0;
}

/* The CIELAB of a colour in linear sRGB, each component from 0 to 1,
   with the D65 white point.  */
static void
linear_to_lab (double r, double g, double b, double lab[3])
{
  double x = (0.4124564 * r + 0.3575761 * g + 0.1804375 * b) / 0.95047;
  double y = 0.2126729 * r + 0.7151522 * g + 0.0721750 * b;
  double z = (0.0193339 * r + 0.1191920 * g + 0.9503041 * b) / 1.08883;
  double fx = lab_f (x), fy = lab_f (y), fz = lab_f (z);
  lab[0] = 116.0 * fy - 16.0;
  lab[1] = 500.0 * (fx - fy);
  lab[2] = 200.0 * (fy - fz);
}

/* The CIELAB of an sRGB colour, with the D65 white point.  */
static void
rgb_to_lab (const uint8_t *rgb, double lab[3])
{
  linear_to_lab (srgb_to_linear_table[rgb[0]], srgb_to_linear_table[rgb[1]],
                 srgb_to_linear_table[rgb[2]], lab);
}

static double
lab_distance2 (const double a[3], const double b[3])
{
  double dl = a[0] - b[0], da = a[1] - b[1], db = a[2] - b[2];
  return dl * dl + da * da + db * db;
}

/* ---------------------------------------------------------------- */
/* Loading */

/* Return (WIDTH HEIGHT PIXELS) for the PNG file FILENAME, where PIXELS
   is a bytevector of 8-bit sRGB.  libpng's simplified API does the
   conversion from any bit depth and colour type, and applies the file's
   gamma if it has one.  */
static SCM
image_load_png (SCM filename)
{
  png_image image;
  memset (&image, 0, sizeof image);
  image.version = PNG_IMAGE_VERSION;

  SCM_ASSERT_TYPE (scm_is_string (filename), filename, SCM_ARG1, "load-png", "string");
  for (size_t i = 0; i < scm_c_string_length (filename); i++)
    if (SCM_CHAR (scm_c_string_ref (filename, i)) == 0)
      scm_misc_error ("load-png", "the file name has a NUL in it: ~S",
                      scm_list_1 (filename));
  char *name = scm_to_locale_string (filename);
  int ok = png_image_begin_read_from_file (&image, name);
  free (name);
  if (!ok)
    scm_misc_error ("load-png", "~A: ~A",
                    scm_list_2 (filename, scm_from_locale_string (image.message)));

  image.format = PNG_FORMAT_RGB;
  size_t size = PNG_IMAGE_SIZE (image);
  /* The image is freed if making the bytevector throws.  */
  scm_dynwind_begin (0);
  scm_dynwind_unwind_handler ((void (*) (void *)) png_image_free, &image, 0);
  SCM bv = scm_c_make_bytevector (size);
  scm_dynwind_end ();
  /* Transparency is not handled: an image with alpha is composed onto
     black.  */
  png_color black = { 0, 0, 0 };
  if (!png_image_finish_read (&image, &black, SCM_BYTEVECTOR_CONTENTS (bv), 0, NULL))
    {
      SCM msg = scm_from_locale_string (image.message);
      png_image_free (&image);
      scm_misc_error ("load-png", "~A: ~A", scm_list_2 (filename, msg));
    }
  return scm_list_3 (scm_from_uint32 (image.width),
                     scm_from_uint32 (image.height), bv);
}

/* ---------------------------------------------------------------- */
/* Shrinking */

/* The weights with which source pixels [0, N) make up output pixel I of
   M, each covering N/M of a source pixel: the area of each source
   pixel that the output pixel covers.  Set *FIRST to the first source
   pixel, and return how many there are, each weight in W.  */
static int
coverage (int i, int m, int n, int *first, double *w)
{
  double a = (double) i * n / m;
  double b = (double) (i + 1) * n / m;
  int j0 = (int) floor (a);
  int j1 = (int) ceil (b);
  if (j1 > n)
    j1 = n;
  if (j1 <= j0)
    j1 = j0 + 1;
  double total = 0;
  for (int j = j0; j < j1; j++)
    {
      double lo = a > j ? a : j;
      double hi = b < j + 1 ? b : j + 1;
      w[j - j0] = hi > lo ? hi - lo : 0;
      total += w[j - j0];
    }
  for (int j = j0; j < j1; j++)
    w[j - j0] = total > 0 ? w[j - j0] / total : 1.0 / (j1 - j0);
  *first = j0;
  return j1 - j0;
}

/* Return PIXELS, of W x H, resized to NEW_W x NEW_H: each new pixel is
   the average of the area of the old it covers, in linear light.  */
static SCM
image_resize (SCM pixels, SCM sw, SCM sh, SCM snew_w, SCM snew_h)
{
  SCM_ASSERT_TYPE (scm_is_bytevector (pixels), pixels, SCM_ARG1, "image-resize",
                   "bytevector");
  int w = scm_to_int (sw), h = scm_to_int (sh);
  int nw = scm_to_int (snew_w), nh = scm_to_int (snew_h);
  if (w < 1 || h < 1 || nw < 1 || nh < 1)
    scm_out_of_range ("image-resize", scm_list_4 (sw, sh, snew_w, snew_h));
  if (SCM_BYTEVECTOR_LENGTH (pixels) < (size_t) w * h * 3)
    scm_misc_error ("image-resize", "the pixels are too few for ~Ax~A",
                    scm_list_2 (sw, sh));
  const uint8_t *src = (const uint8_t *) SCM_BYTEVECTOR_CONTENTS (pixels);

  /* The result first: once the buffers below are made, nothing may
     throw until they are freed.  */
  SCM out = scm_c_make_bytevector ((size_t) nw * nh * 3);
  size_t wmax = (w > h ? w : h) / (nw < nh ? nw : nh) + 3;
  double *wt = malloc (wmax * sizeof *wt);
  float *tmp = malloc ((size_t) nw * h * 3 * sizeof *tmp);
  if (!wt || !tmp)
    {
      free (wt);
      free (tmp);
      scm_report_out_of_memory ();
    }

  /* Across, into TMP, of NW x H, linear.  */
  for (int x = 0; x < nw; x++)
    {
      int first;
      int k = coverage (x, nw, w, &first, wt);
      for (int y = 0; y < h; y++)
        {
          double acc[3] = { 0, 0, 0 };
          for (int j = 0; j < k; j++)
            {
              const uint8_t *p = src + ((size_t) y * w + first + j) * 3;
              for (int c = 0; c < 3; c++)
                acc[c] += wt[j] * srgb_to_linear_table[p[c]];
            }
          for (int c = 0; c < 3; c++)
            tmp[((size_t) y * nw + x) * 3 + c] = acc[c];
        }
    }

  /* Down, into the result.  */
  uint8_t *dst = (uint8_t *) SCM_BYTEVECTOR_CONTENTS (out);
  for (int y = 0; y < nh; y++)
    {
      int first;
      int k = coverage (y, nh, h, &first, wt);
      for (int x = 0; x < nw; x++)
        {
          double acc[3] = { 0, 0, 0 };
          for (int j = 0; j < k; j++)
            for (int c = 0; c < 3; c++)
              acc[c] += wt[j] * tmp[((size_t) (first + j) * nw + x) * 3 + c];
          for (int c = 0; c < 3; c++)
            dst[((size_t) y * nw + x) * 3 + c] = linear_to_srgb (acc[c]);
        }
    }
  free (wt);
  free (tmp);
  scm_remember_upto_here_1 (pixels);
  return out;
}

/* ---------------------------------------------------------------- */
/* Sextants */

/* Bit K of a pattern is pixel K of the cell, counted across then down:
   0 1 / 2 3 / 4 5.  A bit that is set shows the foreground colour.  The
   sextant characters cover every pattern but four: none, all, the left
   column (21) and the right column (42), which are U+0020, U+2588,
   U+258C and U+2590.  */
static uint32_t
pattern_codepoint (int p)
{
  return 0x1FB00 + p - 1 - (p > 21) - (p > 42);
}

/* Floyd-Steinberg dithering, cell by cell.  Once the cell at COL, ROW
   has been matched, each of its pixels inside the image, LIN in linear
   light with its error added, passes what its colour misses on with
   Floyd and Steinberg's weights.  The six pixels of a cell are matched
   together, so the error goes to the nearest pixels not yet matched:
   7/16 to the right, shared across the next cell on the same line,
   and 3/16, 5/16 and 1/16 below left, below and below right, shared
   across the lines of the next row of cells.  At the edges of the
   image, the shares of pixels that are not there go to the others, so
   that no error is lost but at the last cell.  Pixel K shows FG if bit
   K of PATTERN is set, and otherwise BG.  */
static void
diffuse (float *err, int w, int h, int col, int row, double lin[6][3],
         const uint8_t *pal, int fg, int bg, int pattern)
{
  static const double weight[3] = { 3.0, 5.0, 1.0 };
  int right = col < (w - 1) / 2 ? col * 2 + 2 : -1;
  int below = row < (h - 1) / 3 ? row * 3 + 3 : -1;
  for (int k = 0; k < 6; k++)
    {
      int x = col * 2 + (k & 1), y = row * 3 + (k >> 1);
      if (x >= w || y >= h)
        continue;               /* a repeat of the edge, not a pixel */
      const uint8_t *c = pal + 3 * ((pattern >> k) & 1 ? fg : bg);
      double e[3];
      for (int ch = 0; ch < 3; ch++)
        e[ch] = lin[k][ch] - srgb_to_linear_table[c[ch]];
      int tx[11], ty[11], count = 0;
      double wt[11];
      double total = 0;
      if (right >= 0)
        {
          int n = w - right < 2 ? w - right : 2;
          for (int j = 0; j < n; j++)
            {
              tx[count] = right + j;
              ty[count] = y;
              wt[count++] = 7.0 / n;
              total += 7.0 / n;
            }
        }
      if (below >= 0)
        {
          int n = h - below < 3 ? h - below : 3;
          for (int t = 0; t < 3; t++)
            if (x + (t - 1) >= 0 && x + (t - 1) < w)
              for (int j = 0; j < n; j++)
                {
                  tx[count] = x + (t - 1);
                  ty[count] = below + j;
                  wt[count++] = weight[t] / n;
                  total += weight[t] / n;
                }
        }
      for (int t = 0; t < count; t++)
        {
          size_t o = ((size_t) ty[t] * w + tx[t]) * 3;
          for (int ch = 0; ch < 3; ch++)
            err[o + ch] += e[ch] * wt[t] / total;
        }
    }
}

/* Return (COLUMNS ROWS CODEPOINTS FOREGROUND BACKGROUND) for PIXELS, of
   W x H, in sextants of the colours of PALETTE, a bytevector of RGB
   triples: only those whose indices are in COLORS, a bytevector, if it
   is given and not #f.  If DITHER is given and true, the error of each
   cell is spread to the cells after it, by diffuse.  A cell is 2 pixels across and 3 down, and pixels past the
   edge of the image repeat its last row or column.  CODEPOINTS is a
   u32vector and FOREGROUND and BACKGROUND are u8vectors of palette
   indices, each cell by cell, across and then down.

   The foreground shows at most three of the six pixels: a pattern of
   more is drawn as the other with its colours swapped.  So only
   characters in U+1FB00 to U+1FB3B are used, apart from U+258C for a
   left column, and U+0020 for a cell of one colour, whose foreground and
   background are both that colour: a right column is a left column with
   its colours swapped.  */
static SCM
image_to_sextants (SCM pixels, SCM sw, SCM sh, SCM palette, SCM colors,
                   SCM dither)
{
  SCM_ASSERT_TYPE (scm_is_bytevector (pixels), pixels, SCM_ARG1, "image->sextants",
                   "bytevector");
  SCM_ASSERT_TYPE (scm_is_bytevector (palette), palette, SCM_ARG4, "image->sextants",
                   "bytevector");
  int w = scm_to_int (sw), h = scm_to_int (sh);
  if (w < 1 || h < 1)
    scm_out_of_range ("image->sextants", scm_list_2 (sw, sh));
  if (SCM_BYTEVECTOR_LENGTH (pixels) < (size_t) w * h * 3)
    scm_misc_error ("image->sextants", "the pixels are too few for ~Ax~A",
                    scm_list_2 (sw, sh));
  size_t plen = SCM_BYTEVECTOR_LENGTH (palette);
  int n = plen / 3;
  if (n < 1 || n > 256 || plen % 3)
    scm_misc_error ("image->sextants",
                    "the palette must be 1 to 256 RGB triples", SCM_EOL);
  /* The colours that may be used: COLORS, a bytevector of palette
     indices, or every colour of the palette.  */
  int cand[256];
  int m;
  if (SCM_UNBNDP (colors) || scm_is_false (colors))
    {
      m = n;
      for (int j = 0; j < n; j++)
        cand[j] = j;
    }
  else
    {
      SCM_ASSERT_TYPE (scm_is_bytevector (colors), colors, SCM_ARG5,
                       "image->sextants", "bytevector or #f");
      size_t clen = SCM_BYTEVECTOR_LENGTH (colors);
      if (clen < 1 || clen > 256)
        scm_misc_error ("image->sextants",
                        "the colours to use must be 1 to 256 palette indices",
                        SCM_EOL);
      const uint8_t *ci = (const uint8_t *) SCM_BYTEVECTOR_CONTENTS (colors);
      m = clen;
      for (int j = 0; j < m; j++)
        {
          if (ci[j] >= n)
            scm_out_of_range_pos ("image->sextants", colors, scm_from_int (5));
          cand[j] = ci[j];
        }
    }
  const uint8_t *src = (const uint8_t *) SCM_BYTEVECTOR_CONTENTS (pixels);
  const uint8_t *pal = (const uint8_t *) SCM_BYTEVECTOR_CONTENTS (palette);

  /* Indexed by J, for the colour CAND[J].  */
  double pal_lab[256][3];
  for (int j = 0; j < m; j++)
    rgb_to_lab (pal + 3 * cand[j], pal_lab[j]);

  int dithering = !SCM_UNBNDP (dither) && scm_is_true (dither);
  /* With dithering, the error carried to each pixel, in linear light.
     Freed however this procedure is left.  */
  float *err = NULL;
  scm_dynwind_begin (0);
  if (dithering)
    {
      err = calloc ((size_t) w * h * 3, sizeof *err);
      if (!err)
        scm_report_out_of_memory ();
      scm_dynwind_free (err);
    }

  /* Not (w + 1) / 2, which overflows at INT_MAX.  */
  int cols = w / 2 + w % 2, rows = h / 3 + (h % 3 != 0);
  size_t cells = (size_t) cols * rows;
  SCM s_cp = scm_make_u32vector (scm_from_size_t (cells), SCM_INUM0);
  SCM s_fg = scm_make_u8vector (scm_from_size_t (cells), SCM_INUM0);
  SCM s_bg = scm_make_u8vector (scm_from_size_t (cells), SCM_INUM0);
  scm_t_array_handle h_cp, h_fg, h_bg;
  size_t len;
  ssize_t inc;
  uint32_t *cp = scm_u32vector_writable_elements (s_cp, &h_cp, &len, &inc);
  uint8_t *fg = scm_u8vector_writable_elements (s_fg, &h_fg, &len, &inc);
  uint8_t *bg = scm_u8vector_writable_elements (s_bg, &h_bg, &len, &inc);

  double d[6][256];
  for (int row = 0; row < rows; row++)
    for (int col = 0; col < cols; col++)
      {
        /* The distance of each pixel of the cell to each colour, and to
           the nearest colour.  */
        double nearest[6];
        /* With dithering, each pixel in linear light, its error added.
           It is matched clamped to 0 to 1, but its error is taken from
           it clamped only to -1/2 to 3/2, so that error is not lost to
           the clamping, but cannot grow without bound where no colour
           of the palette is near.  */
        double lin[6][3];
        for (int k = 0; k < 6; k++)
          {
            int x = col * 2 + (k & 1), y = row * 3 + (k >> 1);
            if (x >= w) x = w - 1;
            if (y >= h) y = h - 1;
            double lab[3];
            if (dithering)
              {
                size_t o = ((size_t) y * w + x) * 3;
                for (int ch = 0; ch < 3; ch++)
                  {
                    double v = srgb_to_linear_table[src[o + ch]] + err[o + ch];
                    lin[k][ch] = v < -0.5 ? -0.5 : v > 1.5 ? 1.5 : v;
                  }
                double c[3];
                for (int ch = 0; ch < 3; ch++)
                  c[ch] = lin[k][ch] < 0.0 ? 0.0 : lin[k][ch] > 1.0 ? 1.0 : lin[k][ch];
                linear_to_lab (c[0], c[1], c[2], lab);
              }
            else
              rgb_to_lab (src + ((size_t) y * w + x) * 3, lab);
            nearest[k] = DBL_MAX;
            for (int c = 0; c < m; c++)
              {
                d[k][c] = lab_distance2 (lab, pal_lab[c]);
                if (d[k][c] < nearest[k])
                  nearest[k] = d[k][c];
              }
          }

        /* One colour for the whole cell is where the search starts.  */
        int best1 = 0, best2 = 0, best_pattern = 63;
        double best = DBL_MAX;
        for (int c = 0; c < m; c++)
          {
            double e = 0;
            for (int k = 0; k < 6; k++)
              e += d[k][c];
            if (e < best)
              {
                best = e;
                best1 = best2 = c;
              }
          }

        for (int c1 = 0; c1 < m; c1++)
          {
            /* No partner for C1 can do better than the nearest colour
               to each pixel that C1 does not show better.  */
            double bound = 0;
            for (int k = 0; k < 6; k++)
              bound += d[k][c1] < nearest[k] ? d[k][c1] : nearest[k];
            if (bound >= best)
              continue;
            for (int c2 = c1 + 1; c2 < m; c2++)
              {
                double e = 0;
                int pattern = 0;
                int k;
                for (k = 0; k < 6; k++)
                  {
                    if (d[k][c1] <= d[k][c2])
                      {
                        e += d[k][c1];
                        pattern |= 1 << k;
                      }
                    else
                      e += d[k][c2];
                    if (e >= best)
                      break;
                  }
                if (k == 6 && e < best)
                  {
                    best = e;
                    best1 = c1;
                    best2 = c2;
                    best_pattern = pattern;
                  }
              }
          }

        size_t i = (size_t) row * cols + col;
        int p = best_pattern;
        /* From candidates to palette indices.  */
        best1 = cand[best1];
        best2 = cand[best2];

        if (dithering)
          diffuse (err, w, h, col, row, lin, pal, best1, best2, best_pattern);
        /* The foreground shows at most half the cell.  */
        if (__builtin_popcount (p) > 3)
          {
            int t = best1;
            best1 = best2;
            best2 = t;
            p = 63 - p;
          }
        if (p == 42)
          {
            int t = best1;
            best1 = best2;
            best2 = t;
            p = 21;
          }
        if (p == 0 || p == 63)
          {
            int c = p == 0 ? best2 : best1;
            cp[i] = 0x20;
            fg[i] = bg[i] = c;
          }
        else
          {
            cp[i] = p == 21 ? 0x258C : pattern_codepoint (p);
            fg[i] = best1;
            bg[i] = best2;
          }
      }

  scm_array_handle_release (&h_cp);
  scm_array_handle_release (&h_fg);
  scm_array_handle_release (&h_bg);
  scm_dynwind_end ();
  scm_remember_upto_here_2 (pixels, palette);
  return scm_list_5 (scm_from_int (cols), scm_from_int (rows), s_cp, s_fg, s_bg);
}

/* The square of the CIE76 distance between two RGB colours, each a
   list of three bytes: the measure that image->sextants uses.  */
static SCM
image_color_distance2 (SCM a, SCM b)
{
  uint8_t ra[3], rb[3];
  if (scm_ilength (a) != 3)
    scm_wrong_type_arg_msg ("color-distance2", 1, a, "a list of three bytes");
  if (scm_ilength (b) != 3)
    scm_wrong_type_arg_msg ("color-distance2", 2, b, "a list of three bytes");
  for (int c = 0; c < 3; c++)
    {
      ra[c] = scm_to_uint8 (scm_list_ref (a, scm_from_int (c)));
      rb[c] = scm_to_uint8 (scm_list_ref (b, scm_from_int (c)));
    }
  double la[3], lb[3];
  rgb_to_lab (ra, la);
  rgb_to_lab (rb, lb);
  return scm_from_double (lab_distance2 (la, lb));
}

void
pip_image_init (void)
{
  init_tables ();
  scm_c_define_gsubr ("%load-png", 1, 0, 0, image_load_png);
  scm_c_define_gsubr ("%image-resize", 5, 0, 0, image_resize);
  scm_c_define_gsubr ("%image->sextants", 4, 2, 0, image_to_sextants);
  scm_c_define_gsubr ("%color-distance2", 2, 0, 0, image_color_distance2);
}
