/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2009-2023, University of Amsterdam,
                              VU University Amsterdam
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

:- module(test_uri,
          [ test_uri/0
          ]).
:- encoding(utf8).

:- use_module(library(uri)).
:- use_module(library(debug)).
:- use_module(library(plunit)).

test_uri :-
    run_tests([ uri,
                iri,
                uri_authority,
                uri_query,
                uri_encode,
                uri_edit,
                uri_normalize
              ]).

trip_uri_iri(IRI, X) :-
    uri_iri(URI, IRI),
    uri_iri(URI, X).

resolve(In, Out) :-
    uri_resolve(In, 'http://a/b/c/d;p?q', Out).

:- begin_tests(uri).

test(unicode_trip, X == IRI) :-
    IRI = 'http://a.b/\u041a',
    trip_uri_iri(IRI, X).
test(unicode_uri, IRI == URI) :-
    URI = 'http://a.b/\u041a',
    uri_iri(URI, IRI).
test(latin_uri, IRI == URI) :-
    URI = 'http://a.b/\u00a8',
    uri_iri(URI, IRI).

test(resolve, URI == 'g:h')                  :- resolve('g:h', URI).
test(resolve, URI == 'http://a/b/c/g')       :- resolve('g', URI).
test(resolve, URI == 'http://a/b/c/g')       :- resolve('./g', URI).
test(resolve, URI == 'http://a/b/c/g/')      :- resolve('g/', URI).
test(resolve, URI == 'http://a/g')           :- resolve('/g', URI).
test(resolve, URI == 'http://g')             :- resolve('//g', URI).
test(resolve, URI == 'http://a/b/c/d;p?y')   :- resolve('?y', URI).
test(resolve, URI == 'http://a/b/c/g?y')     :- resolve('g?y', URI).
test(resolve, URI == 'http://a/b/c/d;p?q#s') :- resolve('#s', URI).
test(resolve, URI == 'http://a/b/c/g#s')     :- resolve('g#s', URI).
test(resolve, URI == 'http://a/b/c/g?y#s')   :- resolve('g?y#s', URI).
test(resolve, URI == 'http://a/b/c/;x')      :- resolve(';x', URI).
test(resolve, URI == 'http://a/b/c/g;x')     :- resolve('g;x', URI).
test(resolve, URI == 'http://a/b/c/g;x?y#s') :- resolve('g;x?y#s', URI).
test(resolve, URI == 'http://a/b/c/d;p?q')   :- resolve('', URI).
test(resolve, URI == 'http://a/b/c/')        :- resolve('.', URI).
test(resolve, URI == 'http://a/b/c/')        :- resolve('./', URI).
test(resolve, URI == 'http://a/b/')          :- resolve('..', URI).
test(resolve, URI == 'http://a/b/')          :- resolve('../', URI).
test(resolve, URI == 'http://a/b/g')         :- resolve('../g', URI).
test(resolve, URI == 'http://a/')            :- resolve('../..', URI).
test(resolve, URI == 'http://a/')            :- resolve('../../', URI).
test(resolve, URI == 'http://a/g')           :- resolve('../../g', URI).
test(resolve, URI == 'http://a.com/foo') :-
    uri_resolve(foo, 'http://a.com', URI).
test(resolve, URI == 'x:/.//evil.com/x') :-
    uri_resolve('.//evil.com/x', 'x:/', URI).
test(resolve_long, URI == Expected) :-     % path buffer beyond 256 chars
    length(L, 400), maplist(=(0'a), L), atom_codes(Seg, L),
    atomic_list_concat(['http://h/', Seg, '/x'], Base),
    uri_resolve('b%', Base, URI),
    atomic_list_concat(['http://h/', Seg, '/b%'], Expected).

:- end_tests(uri).

:- begin_tests(iri).

test(normalise_uri, NormalURI == 'example://a/b/c/%7Bfoo%7D') :-
    uri_normalized('eXAMPLE://a/./b/../b/%63/%7bfoo%7d', NormalURI).
test(normalise_iri, NormalIRI == 'example://a/b/c/%7Bfoo%7D') :-
    uri_normalized_iri('eXAMPLE://a/./b/../b/%63/%7bfoo%7d', NormalIRI).
test(normalise_iri, NormalIRI == 'http://a.b/a%3F?x') :-        % 3F = '?'
    uri_normalized_iri('http://a.b/a%3f?x', NormalIRI).
test(normalise_iri, NormalIRI == 'http://a.b/a?x=1&y=2') :-
    uri_normalized_iri('http://a.b/a?x=1&y=2', NormalIRI).
test(normalise_iri, NormalIRI == 'http://a.b/a?x=1&y=2#aap') :-
    uri_normalized_iri('http://a.b/a?x=1&y=2#aap', NormalIRI).
test(normalise_iri, NormalIRI == 'http://a.b/a?x=1&y=2#aap%20noot') :-
    uri_normalized_iri('http://a.b/a?x=1&y=2#aap+noot', NormalIRI).
test(normalise_iri, NormalIRI == 'http://a.b:3020/') :-
    uri_normalized_iri('http://a.b:3020/', NormalIRI).
test(query, IRI == 'http://x.y/z?q%3Dr=1%3D2ü&x=y') :-
    uri_iri('http://x.y/z?q%3Dr=1%3D2%C3%BC&x=y', IRI).

:- end_tests(iri).

:- begin_tests(uri_query).

test(break, Q == [a=b,c=d]) :-
    uri_query_components('a=b&c=d', Q).
test(construct, QS == 'a=b&c=d') :-
    uri_query_components(QS, [a=b,c=d]).
test(encode, Q == [name=Value]) :-
    numlist(1, 1050, VL),
    atom_codes(Value, VL),
    uri_query_components(QS, [name=Value]),
    uri_query_components(QS, Q).
test(no_value, Q == [flag='',key=val]) :-
    uri_query_components('flag&key=val', Q).
test(no_value, Q == [a='1',noval='',b='2']) :-
    uri_query_components('a=1;noval;b=2', Q).
test(no_value, Q == [a='1',flag='']) :-
    uri_query_components('a=1&flag', Q).
test(no_value, Q == ['a b'='']) :-
    uri_query_components('a%20b', Q).
test(empty_segment, Q == [a='1',b='x=y',c='']) :-
    uri_query_components('&a=1&&b=x=y&c=&', Q).
test(empty_query, Q == []) :-
    uri_query_components('&', Q).

:- end_tests(uri_query).

:- begin_tests(uri_authority).

test(break, [User,Host,Port] == [jan,'swi-prolog.org', 3040]) :-
    uri_authority_components('jan@swi-prolog.org:3040', C),
    uri_authority_data(user, C, User),
    uri_authority_data(host, C, Host),
    uri_authority_data(port, C, Port).
test(break, [User,Pwd,Host,Port] == [jan,xxx,'swi-prolog.org', 3040]) :-
    uri_authority_components('jan:xxx@swi-prolog.org:3040', C),
    uri_authority_data(user, C, User),
    uri_authority_data(password, C, Pwd),
    uri_authority_data(host, C, Host),
    uri_authority_data(port, C, Port).
test(break, [User,Host,Port] == [jan,'::1', 3040]) :-
    uri_authority_components('jan@[::1]:3040', C),
    uri_authority_data(user, C, User),
    uri_authority_data(host, C, Host),
    uri_authority_data(port, C, Port).
test(break, [User,Host,Port] == [jan,'[::1]ex', 3040]) :-
    uri_authority_components('jan@[::1]ex:3040', C),
    uri_authority_data(user, C, User),
    uri_authority_data(host, C, Host),
    uri_authority_data(port, C, Port).
test(break, [User,Host] == [jan,'::1']) :-
    uri_authority_components('jan@[::1]', C),
    uri_authority_data(user, C, User),
    uri_authority_data(host, C, Host),
    uri_authority_data(port, C, Port),
    assertion(var(Port)).
test(construct, Auth == 'jan@swi-prolog.org:3040') :-
    uri_authority_data(user, C, jan),
    uri_authority_data(host, C, 'swi-prolog.org'),
    uri_authority_data(port, C, 3040),
    uri_authority_components(Auth, C).
test(construct, Auth == 'jan@[::1]:3040') :-
    uri_authority_data(user, C, jan),
    uri_authority_data(host, C, '::1'),
    uri_authority_data(port, C, 3040),
    uri_authority_components(Auth, C).

:- end_tests(uri_authority).

:- begin_tests(uri_encode).

test(query, X == '%3D%26') :-
    uri_encoded(query_value, '=&', X).
test(query, X == 'a%2Bb') :-
    uri_encoded(query_value, 'a+b', X).
test(query, X == 'a%3Ab') :-
    uri_encoded(query_value, 'a:b', X).
test(query, X == 'a b') :-
    uri_encoded(query_value, X, 'a+b').
test(path, X == 'a+b') :-
    uri_encoded(path, 'a+b', X).
test(path, X == 'a+b') :-
    uri_encoded(path, X, 'a+b').
test(path, X == 'a%3Ab') :-
    uri_encoded(path, 'a:b', X).
test(path, X == '=&') :-
    uri_encoded(path, '=&', X).
test(path, X == '/a%20b%3F') :-
    uri_encoded(path, '/a b?', X).
test(path, X == '%25') :-
    uri_encoded(path, '%', X).
test(path, X == '%C3%B6%C3%A4%C3%BC%C3%B5') :-
    atom_codes(Path, [246, 228, 252, 245]),
    uri_encoded(path, Path, X).

:- end_tests(uri_encode).

:- begin_tests(uri_edit).

test(path, URI == 'http://my.com:4242/test') :-
    uri_edit([path(test)], 'http://my.com:4242', URI).
test(path, URI == 'http://my.com:4242/test') :-
    uri_edit([path('/test')], 'http://my.com:4242', URI).
test(path, URI == 'http://my.com:4242/test') :-
    uri_edit([path('/test')], 'http://my.com:4242/tmp', URI).
test(path, URI == 'http://my.com:4242/tmp/test') :-
    uri_edit([path('test')], 'http://my.com:4242/tmp/', URI).

:- end_tests(uri_edit).

:- begin_tests(uri_normalize).

test(dot_authority, N == '/.//evil.com/x') :-
    uri_normalized('/.//evil.com/x', N).
test(dot_authority, N == '/.//evil.com') :-
    uri_normalized('/%2e//evil.com', N).
test(dot_authority, N == 'http:/.//evil.com/x') :-
    uri_normalized('http:/.//evil.com/x', N).
test(auth_at, N == 'http://evil.com%40good.com/x') :-
    uri_normalized('http://evil.com%40good.com/x', N).
test(auth_colon, N == 'http://host%3A8080/') :-
    uri_normalized('http://host%3A8080/', N).
test(slash, N == '/public%2F..%2Fadmin') :-
    uri_normalized('/public%2F..%2Fadmin', N).
test(percent, N == 'http://a/%252e') :-
    uri_normalized_iri('http://a/%252e', N).
test(unreserved, N == 'http://a.com/~user/A') :-
    uri_normalized('http://a.com/%7Euser/%41', N).
test(overlong, true(X \== '../')) :-
    uri_encoded(path, X, '%C0%AE%C0%AE%C0%AF').
test(surrogate, Codes == [0xED, 0xA0, 0x80]) :-
    uri_encoded(path, X, '%ED%A0%80'),
    atom_codes(X, Codes).
test(too_large, Codes == [0xF4, 0x90, 0x80, 0x80]) :-
    uri_encoded(path, X, '%F4%90%80%80'),
    atom_codes(X, Codes).
test(five_bytes, Codes == [0xF8, 0x88, 0x80, 0x80, 0x80]) :-
    uri_encoded(path, X, '%F8%88%80%80%80'),
    atom_codes(X, Codes).

:- end_tests(uri_normalize).
