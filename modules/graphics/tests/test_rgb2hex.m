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
assert_isequal(rgb2hex([1 0.5 0]), "#FF8000");
assert_isequal(rgb2hex([1 0 0; 0 0 1]), ["#FF0000"; "#0000FF"]);
assert_isequal(rgb2hex(uint8([255 128 0])), "#FF8000");
assert_isequal(rgb2hex(uint16([65535 0 32768])), "#FF0080");
assert_isequal(rgb2hex(single([0.2 0.4 0.6])), "#336699");
assert_isequal(rgb2hex([0.5 0.5 0.5]), "#808080");
assert_isequal(rgb2hex([127.5/255 0.002 0.998]), "#8001FE");
assert_isequal(rgb2hex(cat(3, [1 0; 0 1], [0 0; 1 1], [0 1; 0 1])), ...
  ["#FF0000" "#0000FF"; "#00FF00" "#FFFFFF"]);
assert_isequal(size(rgb2hex(zeros(0, 3))), [0 0]);
%=============================================================================
% the short form rounds each component to one digit
assert_isequal(rgb2hex([1 0 0], 'Shorthand', true), "#F00");
assert_isequal(rgb2hex([1 0 0; 1 0.5 0], 'Shorthand', true), ["#F00"; "#F80"]);
%=============================================================================
% the two conversions undo each other
assert_isequal(hex2rgb(rgb2hex([1 0 0; 0 1 1])), [1 0 0; 0 1 1]);
%=============================================================================
assert_checkerror('rgb2hex(int8([1 2 3]));', ...
  _('RGB values must be double, single, uint8 or uint16.'), 'Nelson:rgb2hex:invalidType');
assert_checkerror('rgb2hex([1 0]);', ...
  _('RGB values must be an m-by-3 or m-by-n-by-3 array.'), 'Nelson:rgb2hex:invalidShape');
assert_checkerror('rgb2hex([2 0 0]);', ...
  _('Double or single RGB values must be in the range [0, 1].'), 'Nelson:rgb2hex:outOfRange');
%=============================================================================
