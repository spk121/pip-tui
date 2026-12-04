#include <libguile.h>
#include <png.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>
#include "pip_png.h"

SCM pip_png_read(SCM sfilename) {
  char *filename = scm_to_locale_string (sfilename);
  FILE *fp = fopen (filename, "rb");
  if (fp == NULL)
    {
      int err = errno;
      SCM sname = scm_from_locale_string (filename);
      free (filename);
      scm_syserror_msg ("read-png", "~A: ~A",
                        scm_list_2 (sname, scm_strerror (scm_from_int (err))),
                        err);
    }
  free (filename);

  png_structp png = png_create_read_struct (PNG_LIBPNG_VER_STRING,
                                            NULL, NULL, NULL);
  png_infop info = png ? png_create_info_struct (png) : NULL;
  /* volatile: these are modified after setjmp and read after longjmp.  */
  png_bytep * volatile row_pointers = NULL;
  volatile int height = 0;
  volatile int out_of_memory = 0;
  int width;

  if (png == NULL || info == NULL)
    {
      png_destroy_read_struct (&png, &info, NULL);
      fclose (fp);
      scm_misc_error ("read-png", "could not allocate libpng structures",
                      SCM_EOL);
    }

  if (setjmp (png_jmpbuf (png)))
    {
      /* libpng reported an error while reading.  */
      if (row_pointers)
        {
          for (int y = 0; y < height; y++)
            free (row_pointers[y]);
          free (row_pointers);
        }
      png_destroy_read_struct (&png, &info, NULL);
      fclose (fp);
      if (out_of_memory)
        scm_report_out_of_memory ();
      scm_misc_error ("read-png", "~A is not a readable PNG file",
                      scm_list_1 (sfilename));
    }

  png_init_io (png, fp);
  png_read_info (png, info);

  width = png_get_image_width (png, info);
  png_byte color_type = png_get_color_type (png, info);
  png_byte bit_depth = png_get_bit_depth (png, info);

  // Read any color_type into 8bit depth, RGBA format.
  // See http://www.libpng.org/pub/png/libpng-manual.txt

  if (bit_depth == 16)
    png_set_strip_16 (png);

  if (color_type == PNG_COLOR_TYPE_PALETTE)
    png_set_palette_to_rgb (png);

  // PNG_COLOR_TYPE_GRAY_ALPHA is always 8 or 16bit depth.
  if (color_type == PNG_COLOR_TYPE_GRAY && bit_depth < 8)
    png_set_expand_gray_1_2_4_to_8 (png);

  if (png_get_valid (png, info, PNG_INFO_tRNS))
    png_set_tRNS_to_alpha (png);

  // These color_type don't have an alpha channel then fill it with 0xff.
  if (color_type == PNG_COLOR_TYPE_RGB ||
      color_type == PNG_COLOR_TYPE_GRAY ||
      color_type == PNG_COLOR_TYPE_PALETTE)
    png_set_filler (png, 0xFF, PNG_FILLER_AFTER);

  if (color_type == PNG_COLOR_TYPE_GRAY ||
      color_type == PNG_COLOR_TYPE_GRAY_ALPHA)
    png_set_gray_to_rgb (png);

  png_read_update_info (png, info);

  int image_height = png_get_image_height (png, info);
  row_pointers = (png_bytep *) calloc (image_height, sizeof (png_bytep));
  if (row_pointers == NULL)
    {
      out_of_memory = 1;
      png_error (png, "out of memory");
    }
  for (int y = 0; y < image_height; y++)
    {
      row_pointers[y] = (png_byte *) malloc (png_get_rowbytes (png, info));
      if (row_pointers[y] == NULL)
        {
          out_of_memory = 1;
          png_error (png, "out of memory");
        }
      height = y + 1;
    }

  png_read_image (png, row_pointers);
  png_destroy_read_struct (&png, &info, NULL);
  fclose (fp);

  char cmd[200];
  snprintf (cmd, sizeof cmd, "(make-typed-array 'u32 0 '(0 %d) '(0 %d))",
            height - 1, width - 1);
  SCM arr = scm_c_eval_string (cmd);

  for (int y = 0; y < height; y++)
    {
      png_bytep row = row_pointers[y];
      for (int x = 0; x < width; x++)
        {
          uint32_t px;
          memcpy (&px, &row[x * 4], sizeof px);
          scm_array_set_x (arr, scm_from_uint32 (px),
                           scm_list_2 (scm_from_int (y), scm_from_int (x)));
        }
      free (row_pointers[y]);
    }
  free (row_pointers);
  return arr;
}

void
pip_png_init ()
{
  scm_c_define_gsubr ("%read-png", 1, 0, 0, pip_png_read);
}

#if 0

void write_png_file(char *filename) {
  int y;

  FILE *fp = fopen(filename, "wb");
  if(!fp) abort();

  png_structp png = png_create_write_struct(PNG_LIBPNG_VER_STRING, NULL, NULL, NULL);
  if (!png) abort();

  png_infop info = png_create_info_struct(png);
  if (!info) abort();

  if (setjmp(png_jmpbuf(png))) abort();

  png_init_io(png, fp);

  // Output is 8bit depth, RGBA format.
  png_set_IHDR(
	       png,
	       info,
	       width, height,
	       8,
	       PNG_COLOR_TYPE_RGBA,
	       PNG_INTERLACE_NONE,
	       PNG_COMPRESSION_TYPE_DEFAULT,
	           PNG_FILTER_TYPE_DEFAULT
	       );
  png_write_info(png, info);

  // To remove the alpha channel for PNG_COLOR_TYPE_RGB format,
  // Use png_set_filler().
  //png_set_filler(png, 0, PNG_FILLER_AFTER);

  png_write_image(png, row_pointers);
  png_write_end(png, NULL);

  for(int y = 0; y < height; y++) {
    free(row_pointers[y]);
  }
  free(row_pointers);

  fclose(fp);
}

void process_png_file() {
  for(int y = 0; y < height; y++) {
    png_bytep row = row_pointers[y];
    for(int x = 0; x < width; x++) {
      png_bytep px = &(row[x * 4]);
      // Do something awesome for each pixel here...
      //printf("%4d, %4d = RGBA(%3d, %3d, %3d, %3d)\n", x, y, px[0], px[1], px[2], px[3]);
    }
  }
}

#endif
