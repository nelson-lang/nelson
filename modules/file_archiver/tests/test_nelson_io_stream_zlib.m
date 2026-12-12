%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--CLI MODE-->
%=============================================================================
% zlib streams (RFC 1950) are decompressed; they are not written
compressed = uint8([120 156 203 72 205 201 201 7 0 6 44 2 21]);
bytes = nelson.io.internal.streamDecompress('zlib', compressed, Inf, Inf);
asserts.isequal(class(bytes), 'uint8');
asserts.isequal(char(bytes), 'hello');
%=============================================================================
% a stored (uncompressed) block
stored = uint8([120 1 1 3 0 252 255 97 98 99 2 77 1 39]);
asserts.isequal(char(nelson.io.internal.streamDecompress('zlib', stored, Inf, Inf)), 'abc');
%=============================================================================
asserts.checkerror('nelson.io.internal.streamDecompress(''zlib'', compressed, 3, Inf)', ...
  getString(message('Nelson:io:gzip:tooLarge')));
msg = sprintf(getString(message('Nelson:io:zlib:invalidData')), '');
try
  nelson.io.internal.streamDecompress('zlib', compressed(1:6), Inf, Inf);
  asserts.istrue(false);
catch err
  asserts.isequal(err.identifier, 'Nelson:io:zlib:invalidData');
  asserts.istrue(startsWith(err.message, msg));
end
%=============================================================================
% gzip data is not a zlib stream
gzipped = nelson.io.internal.streamCompress('gzip', uint8('hello'), 6, 0);
asserts.isequal(char(nelson.io.internal.streamDecompress('gzip', gzipped, Inf, Inf)), 'hello');
try
  nelson.io.internal.streamDecompress('zlib', gzipped, Inf, Inf);
  asserts.istrue(false);
catch err
  asserts.isequal(err.identifier, 'Nelson:io:zlib:invalidData');
end
%=============================================================================
asserts.checkerror('nelson.io.internal.streamCompress(''zlib'', uint8(''abc''), 6, 0)', ...
  getString(message('Nelson:io:zlib:decompressOnly')));
%=============================================================================
asserts.isequal(nelson.io.internal.streamVersion('zlib'), nelson.io.internal.streamVersion('gzip'));
%=============================================================================
