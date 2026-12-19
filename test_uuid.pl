/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2024, SWI-Prolog Solutions b.v.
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

:- module(test_uuid,
          [ test_uuid/0
          ]).
:- use_module(library(uuid)).
:- use_module(library(plunit)).

/** <module> Test UUID library

Merely tests that the library loads and basic functionality works.
*/

test_uuid :-
    run_tests([ uuid
              ]).

:- begin_tests(uuid).

test(trip) :-
    uuid(UUID),
    is_uuid(UUID).
test(int_version, V-Var == 4-2) :-
    (   current_predicate(uuid:ossp_uuid/2)
    ->  uuid(U, [version(4), format(integer)])
    ;   uuid(U, [format(integer)])
    ),
    V is (U>>76) /\ 0xf,
    Var is (U>>62) /\ 0x3.

test(v5_text, [ condition(ossp_uuid),
                all(U == ['e5f6b3bb-4ff4-5f5a-91fe-d5291a856fc1',
                          'e5f6b3bb-4ff4-5f5a-91fe-d5291a856fc1'])
              ]) :-
    member(DNS, ['www.swi-prolog.org', "www.swi-prolog.org"]),
    uuid(U, [version(5), dns(DNS)]).
test(v5_utf8, [ condition(ossp_uuid),
                U == '277a1537-6be0-5f8f-a54f-e346dcd07e4e'
              ]) :-
    uuid(U, [version(5), url("https://example.org/caf\u00e9")]).
test(v3, [ condition(ossp_uuid),
           U == '48871f40-ecc1-352d-9e14-1a2d61702f7e'
         ]) :-
    uuid(U, [version(3), dns('www.swi-prolog.org')]).

:- end_tests(uuid).

ossp_uuid :-
    current_predicate(uuid:ossp_uuid/2).
