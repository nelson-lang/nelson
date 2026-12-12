%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
assert_isapprox(hex2rgb('#FF8000'), [1 128/255 0], 1e-15);
assert_isapprox(hex2rgb('#F80'), [1 136/255 0], 1e-15);
assert_isapprox(hex2rgb('#ff8000'), [1 128/255 0], 1e-15);
assert_isequal(hex2rgb(["#FF0000" "#00FF00"]), [1 0 0; 0 1 0]);
assert_isequal(hex2rgb({'#FF0000'; '#0000FF'}), [1 0 0; 0 0 1]);
assert_isequal(hex2rgb(['#FF0000'; '#00FF00']), [1 0 0; 0 1 0]);
% an array of codes gives one page per component
rgb = hex2rgb(["#FF0000" "#00FF00"; "#0000FF" "#FFFFFF"]);
assert_isequal(size(rgb), [2 2 3]);
assert_isequal(squeeze(rgb(2, 1, :))', [0 0 1]);
assert_isequal(size(hex2rgb(strings(0, 1))), [0 3]);
%=============================================================================
assert_isequal(hex2rgb('#FF8000', 'OutputType', 'uint8'), uint8([255 128 0]));
assert_isequal(hex2rgb('#FF8000', 'OutputType', 'uint16'), uint16([65535 32896 0]));
assert_isequal(class(hex2rgb('#FF8000', 'OutputType', 'single')), 'single');
%=============================================================================
msg = _('Hexadecimal color codes must be ''#'' followed by 3 or 6 hexadecimal digits.');
assert_checkerror('hex2rgb(''FF8000'');', msg, 'Nelson:hex2rgb:invalidHex');
assert_checkerror('hex2rgb(''#GG0000'');', msg, 'Nelson:hex2rgb:invalidHex');
assert_checkerror('hex2rgb(5);', msg, 'Nelson:hex2rgb:invalidHex');
assert_checkerror('hex2rgb(''#FF8000'', ''OutputType'', ''int8'');', ...
  _('OutputType must be ''double'', ''single'', ''uint8'' or ''uint16''.'), 'Nelson:hex2rgb:invalidOutputType');
%=============================================================================
