/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2012-2021, VU University Amsterdam
			      CWI, Amsterdam
			      SWI-Prolog Solutions b.v.
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/

#include <config.h>
#ifdef HAVE_OSSP_UUID_H
#include <ossp/uuid.h>
#else
#include <uuid.h>
#endif

#include <SWI-Prolog.h>
#include <SWI-Stream.h>
#include <assert.h>
#if defined(HAVE_OSSP_UUID_H)
#include <ossp/uuid.h>
#else
#include <uuid.h>
#endif

/* Seems to be defined in some MinGW installations.  The
 * ossp-uuid header defines the types using typedef, so
 * we can safely kill these macros
 */
#undef UUID
#undef uuid_t

static atom_t ATOM_atom;
static atom_t ATOM_integer;

static PL_option_t uuid_options[] =
{ PL_OPTION("version", OPT_TERM),
  PL_OPTION("format",  OPT_TERM),
  PL_OPTION("dns",     OPT_TERM),
  PL_OPTION("url",     OPT_TERM),
  PL_OPTION("oid",     OPT_TERM),
  PL_OPTION("x500",    OPT_TERM),
  PL_OPTIONS_END
};

static foreign_t
pl_uuid(term_t UUID, term_t options)
{ unsigned int mode = UUID_MAKE_V1;
  atom_t format = ATOM_atom;
  uuid_t *uuid;
  char *ns = NULL;
  char *str = NULL;
  int rc;
  uuid_rc_t urc;
  term_t version = 0, fmt = 0, dns = 0, url = 0, oid = 0, x500 = 0, nsarg = 0;

  if ( !PL_scan_options(options, 0, "uuid_option", uuid_options,
			&version, &fmt, &dns, &url, &oid, &x500) )
    return false;

  if ( version )
  { int v;

    if ( !PL_get_integer_ex(version, &v) )
      return false;
    switch(v)
    { case 1: mode = UUID_MAKE_V1; break;
      case 2: mode = UUID_MAKE_MC; break;
      case 3: mode = UUID_MAKE_V3; break;
      case 4: mode = UUID_MAKE_V4; break;
      case 5: mode = UUID_MAKE_V5; break;
      default: return PL_domain_error("uuid_version", version);
    }
  }
  if ( fmt )
  { if ( !PL_get_atom_ex(fmt, &format) )
      return false;
    if ( format != ATOM_atom && format != ATOM_integer )
      return PL_domain_error("uuid_format", fmt);
  }
  if ( dns )       { ns = "ns:DNS";  nsarg = dns;  }
  else if ( url )  { ns = "ns:URL";  nsarg = url;  }
  else if ( oid )  { ns = "ns:OID";  nsarg = oid;  }
  else if ( x500 ) { ns = "ns:X500"; nsarg = x500; }
  if ( nsarg )
  { if ( !PL_get_chars(nsarg, &str,
		       CVT_ATOM|CVT_STRING|CVT_LIST|REP_UTF8|CVT_EXCEPTION) )
      return false;
    if ( mode == UUID_MAKE_V1 )
      mode = UUID_MAKE_V3;
  }

  switch(mode)
  { case UUID_MAKE_V1:
    case UUID_MAKE_MC:
    case UUID_MAKE_V4:
      uuid_create(&uuid);
      if ( (urc=uuid_make(uuid, mode)) != UUID_RC_OK )
	return PL_warning("UUID: make: %s\n", uuid_error(urc));
      break;
    case UUID_MAKE_V3:
    case UUID_MAKE_V5:
    { uuid_t *uuid_ns;

      if ( !ns )
	return PL_existence_error("uuid_context", options);

      uuid_create(&uuid);
      uuid_create(&uuid_ns);
      uuid_load(uuid_ns, ns);
      if ( (urc=uuid_make(uuid, mode, uuid_ns, str)) != UUID_RC_OK )
	return PL_warning("UUID: make: %s\n", uuid_error(urc));
      uuid_destroy(uuid_ns);
      break;
    }
    default:
      assert(0);
      return false;
  }

  if ( format == ATOM_atom )
  { char buf[UUID_LEN_STR+1];
    void *ptr = buf;
    size_t datalen = sizeof(buf);

    if ( (urc=uuid_export(uuid, UUID_FMT_STR, &ptr, &datalen)) != UUID_RC_OK )
      return PL_warning("UUID: export: %s\n", uuid_error(urc));
    rc = PL_unify_chars(UUID, PL_ATOM|REP_ISO_LATIN_1, (size_t)-1, buf);
  } else if ( format == ATOM_integer )
  { char buf[UUID_LEN_SIV+1];
    void *ptr = buf;
    size_t datalen = sizeof(buf);
    term_t tmp = PL_new_term_ref();

    if ( (urc=uuid_export(uuid, UUID_FMT_SIV, &ptr, &datalen)) != UUID_RC_OK )
      return PL_warning("UUID: export: %s\n", uuid_error(urc));
    rc = ( PL_chars_to_term(buf, tmp) &&
	   PL_unify(UUID, tmp)
	 );
  } else
  { assert(0);
    return false;
  }

  uuid_destroy(uuid);

  return rc;
}


install_t
install_uuid(void)
{ ATOM_atom    = PL_new_atom("atom");
  ATOM_integer = PL_new_atom("integer");

  PL_register_foreign("ossp_uuid", 2, pl_uuid, 0);
}

