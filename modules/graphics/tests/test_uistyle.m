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
s = uistyle();
assert_isequal(class(s), 'uistyle');
assert_isequal(properties(s), {'BackgroundColor'; 'FontColor'; 'FontWeight'; 'FontAngle'; ...
  'FontName'; 'HorizontalAlignment'; 'HorizontalClipping'; 'IconAlignment'; 'Interpreter'; 'Icon'});
assert_isequal(s.BackgroundColor, []);
assert_isequal(s.FontColor, []);
assert_isequal(s.FontWeight, '');
assert_isequal(s.HorizontalAlignment, '');
assert_istrue(isequal(uistyle(), uistyle()));
%=============================================================================
% colors become RGB triplets, texts become lower case char
s = uistyle('BackgroundColor', 'r', 'fontcolor', '#FF8800', 'FontWeight', "BOLD", ...
  'FontAngle', 'Italic', 'FontName', "Courier New", 'HorizontalAlignment', 'center');
assert_isequal(s.BackgroundColor, [1 0 0]);
assert_isapprox(s.FontColor, [1 0.5333 0], 1e-4);
assert_isequal(s.FontWeight, 'bold');
assert_isequal(s.FontAngle, 'italic');
assert_isequal(s.FontName, 'Courier New');
assert_isequal(s.HorizontalAlignment, 'center');
assert_isequal(uistyle('BackgroundColor', 'blue').BackgroundColor, [0 0 1]);
assert_isequal(uistyle('BackgroundColor', uint8([255 0 0])).BackgroundColor, [1 0 0]);
assert_isequal(uistyle('BackgroundColor', [0.2 0.4 0.6]).BackgroundColor, [0.2 0.4 0.6]);
assert_isequal(uistyle('BackgroundColor', []).BackgroundColor, []);
assert_isequal(uistyle(struct('FontWeight', 'bold')).FontWeight, 'bold');
% a property set after construction is checked too
s = uistyle();
s.FontWeight = 'bold';
assert_isequal(s.FontWeight, 'bold');
s.FontWeight = '';
assert_isequal(s.FontWeight, '');
%=============================================================================
% a uistyle is a value: copies are independent
a = uistyle('FontWeight', 'bold');
b = a;
b.FontWeight = 'normal';
assert_isequal(a.FontWeight, 'bold');
% styles concatenate
v = [uistyle('FontWeight', 'bold'); uistyle()];
assert_isequal(size(v), [2 1]);
assert_isequal(v(1).FontWeight, 'bold');
%=============================================================================
assert_checkerror('uistyle(''BackgroundColor'', [1 0])', ...
  'Color must be an RGB triplet, a hexadecimal code, a color name or [].', 'Nelson:uistyle:invalidColor');
assert_checkerror('uistyle(''BackgroundColor'', [2 0 0])', ...
  'Color must be an RGB triplet, a hexadecimal code, a color name or [].', 'Nelson:uistyle:invalidColor');
assert_checkerror('uistyle(''BackgroundColor'', ''none'')', ...
  'Color must be an RGB triplet, a hexadecimal code, a color name or [].', 'Nelson:uistyle:invalidColor');
assert_checkerror('uistyle(''FontWeight'', ''heavy'')', ...
  'FontWeight must be ''normal'', ''bold'' or ''''.', 'Nelson:uistyle:invalidFontWeight');
assert_checkerror('uistyle(''FontAngle'', ''oblique'')', ...
  'FontAngle must be ''normal'', ''italic'' or ''''.', 'Nelson:uistyle:invalidFontAngle');
assert_checkerror('uistyle(''FontName'', 5)', 'FontName must be a text or ''''.', ...
  'Nelson:uistyle:invalidFontName');
assert_checkerror('uistyle(''HorizontalAlignment'', ''middle'')', ...
  'HorizontalAlignment must be ''left'', ''center'', ''right'' or ''''.', ...
  'Nelson:uistyle:invalidHorizontalAlignment');
assert_checkerror('uistyle(''HorizontalClipping'', ''clip'')', ...
  'HorizontalClipping must be ''left'', ''right'' or ''''.', 'Nelson:uistyle:invalidHorizontalClipping');
assert_checkerror('uistyle(''Interpreter'', ''foo'')', ...
  'Interpreter must be ''none'', ''html'', ''latex'', ''tex'' or ''''.', 'Nelson:uistyle:invalidInterpreter');
assert_checkerror('uistyle(''Foo'', 1)', 'Unknown uistyle property: Foo.', 'Nelson:uistyle:unknownProperty');
assert_checkerror('uistyle(''FontWeight'')', 'Property name and value pairs expected.', ...
  'Nelson:uistyle:pairsExpected');
%=============================================================================
% display: only the properties set, or all of them when none is
txt = evalc('s = uistyle(''BackgroundColor'', [1 0 0], ''FontWeight'', ''bold'')');
assert_istrue(contains(txt, 'uistyle with properties:'));
assert_istrue(contains(txt, 'BackgroundColor: [1 0 0]'));
assert_istrue(contains(txt, 'FontWeight: ''bold'''));
assert_isfalse(contains(txt, 'FontAngle'));
txt = evalc('e = uistyle()');
assert_istrue(contains(txt, 'FontAngle: '''''));
assert_istrue(contains(txt, 'Icon: '''''));
%=============================================================================
