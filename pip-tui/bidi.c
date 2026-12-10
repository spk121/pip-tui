#include <libguile.h>
#include <fribidi.h>
#include <limits.h>
#include <stdlib.h>

#include "bidi.h"

SCM bidi_LTR;
SCM bidi_RTL;
SCM bidi_ON;
SCM bidi_WLTR;
SCM bidi_WRTL;

/* STR as UTF-32, of *LEN characters, which fribidi counts in an int.  Free
   it after use.  */
static FriBidiChar *
utf32_arg (SCM str, size_t *len, const char *who)
{
  FriBidiChar *c;
  SCM_ASSERT_TYPE (scm_is_string (str), str, SCM_ARG1, who, "string");
  if (scm_c_string_length (str) > (size_t) INT_MAX)
    scm_out_of_range (who, str);
  c = (FriBidiChar *) scm_to_utf32_stringn (str, len);
  return c;
}

SCM
bidi_string_logical_to_visual (SCM str, SCM alignment)
{
  static const char who[] = "%string-logical->visual";
  FriBidiParType c_alignment;
  size_t c_len_in;
  FriBidiChar *c_u32str_in, *c_u32str_out;
  SCM ret;
  int a = scm_to_int (alignment);

  if (a != FRIBIDI_PAR_LTR && a != FRIBIDI_PAR_RTL && a != FRIBIDI_PAR_ON
      && a != FRIBIDI_PAR_WLTR && a != FRIBIDI_PAR_WRTL)
    scm_out_of_range_pos (who, alignment, scm_from_int (2));
  c_alignment = (FriBidiParType) a;
  c_u32str_in = utf32_arg (str, &c_len_in, who);
  /* One more, so that an empty string allocates.  */
  c_u32str_out = malloc ((c_len_in + 1) * sizeof (FriBidiChar));
  if (!c_u32str_out)
    {
      free (c_u32str_in);
      scm_report_out_of_memory ();
    }
  if (c_len_in > 0
      && !fribidi_log2vis (c_u32str_in, (FriBidiStrIndex) c_len_in, &c_alignment,
                           c_u32str_out, NULL, NULL, NULL))
    {
      free (c_u32str_in);
      free (c_u32str_out);
      scm_misc_error (who, "fribidi could not reorder the string", SCM_EOL);
    }
  free (c_u32str_in);
  /* Freed however scm_from_utf32_stringn is left.  */
  scm_dynwind_begin (0);
  scm_dynwind_free (c_u32str_out);
  ret = scm_from_utf32_stringn ((scm_t_wchar *) c_u32str_out, c_len_in);
  scm_dynwind_end ();
  return ret;
}

SCM
bidi_get_par_direction (SCM str)
{
  FriBidiCharType *types;
  size_t len;
  FriBidiChar *c_str;
  FriBidiParType ptype;

  c_str = utf32_arg (str, &len, "%string-par-direction");
  types = malloc ((len + 1) * sizeof (FriBidiCharType));
  if (!types)
    {
      free (c_str);
      scm_report_out_of_memory ();
    }
  fribidi_get_bidi_types (c_str, (FriBidiStrIndex) len, types);
  ptype = fribidi_get_par_direction (types, (FriBidiStrIndex) len);
  free (types);
  free (c_str);
  return scm_from_int (ptype);
}

void
bidi_init ()
{
  scm_c_define_gsubr ("%string-logical->visual", 2, 0, 0, bidi_string_logical_to_visual);
  scm_c_define_gsubr ("%string-par-direction", 1, 0, 0, bidi_get_par_direction);
  bidi_LTR = scm_permanent_object (scm_c_define ("LTR", scm_from_int (FRIBIDI_PAR_LTR)));
  bidi_RTL = scm_permanent_object (scm_c_define ("RTL", scm_from_int (FRIBIDI_PAR_RTL)));
  bidi_WLTR = scm_permanent_object (scm_c_define ("WLTR", scm_from_int (FRIBIDI_PAR_WLTR)));
  bidi_WRTL = scm_permanent_object (scm_c_define ("WRTL", scm_from_int (FRIBIDI_PAR_WRTL)));
  bidi_ON = scm_permanent_object (scm_c_define ("ON", scm_from_int (FRIBIDI_PAR_ON)));
}
