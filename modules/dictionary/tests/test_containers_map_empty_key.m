%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% the empty character vector is a valid char key like any other
%=============================================================================
% assignment, isKey, subsref, keys, values, Count, remove
m = containers.Map();
m('') = {'a'};
asserts.istrue(isKey(m, ''));
asserts.isequal(isKey(m, {'', 'x'}), [true, false]);
asserts.isequal(double(m.Count), 1);
asserts.isequal(length(m), 1);
asserts.isequal(m(''), {'a'});
asserts.isequal(keys(m), {''});
asserts.isequal(values(m), {{'a'}});
asserts.isequal(values(m, {''}), {{'a'}});
m('') = 5;
asserts.isequal(m(''), 5);
asserts.isequal(double(m.Count), 1);
m('b') = 6;
asserts.isequal(keys(m), {'', 'b'});
asserts.isequal(values(m), {5, 6});
remove(m, '');
asserts.isfalse(isKey(m, ''));
asserts.isequal(keys(m), {'b'});
asserts.isequal(double(m.Count), 1);
asserts.checkerror('m('''')', _('The specified key is not present in this container.'));
%=============================================================================
% every empty char and the empty string are the same key
m = containers.Map('KeyType', 'char', 'ValueType', 'any');
m(char(zeros(1, 0))) = 1;
asserts.istrue(isKey(m, ''));
asserts.istrue(isKey(m, ""));
asserts.isequal(m(""), 1);
m('') = 2;
asserts.isequal(double(m.Count), 1);
asserts.isequal(m(char(zeros(1, 0))), 2);
remove(m, "");
asserts.isequal(double(m.Count), 0);
%=============================================================================
% construction from a cell of keys holding '' (cell and numeric values)
m = containers.Map({'', 'b'}, {1, 2});
asserts.isequal(double(m.Count), 2);
asserts.istrue(isKey(m, ''));
asserts.isequal(m(''), 1);
asserts.isequal(keys(m), {'', 'b'});
asserts.isequal(values(m, {'b', ''}), {2, 1});
remove(m, {''});
asserts.isequal(keys(m), {'b'});

m = containers.Map({'b', ''}, [2 1]);
asserts.isequal(double(m.Count), 2);
asserts.istrue(isKey(m, ''));
asserts.isequal(m(''), 1);
asserts.isequal(values(m), {1, 2});

m = containers.Map('', 7);
asserts.isequal(keys(m), {''});
asserts.isequal(m(''), 7);
%=============================================================================
% the interpreted (non-native) storage keeps '' too
m = containers.Map({'', 'b'}, {1, 'x'}, 'UniformValues', false);
asserts.isequal(double(m.Count), 2);
asserts.istrue(isKey(m, ''));
asserts.isequal(m(''), 1);
m('') = 3;
asserts.isequal(m(''), 3);
asserts.isequal(double(m.Count), 2);
asserts.isequal(keys(m), {'', 'b'});
asserts.isequal(values(m), {3, 'x'});
remove(m, '');
asserts.isfalse(isKey(m, ''));
asserts.isequal(keys(m), {'b'});
%=============================================================================
% concatenation and equality carry the empty key
m1 = containers.Map('', 1);
m2 = containers.Map('b', 2);
m3 = [m1; m2];
asserts.isequal(keys(m3), {'', 'b'});
asserts.istrue(isequal(m1, containers.Map({''}, {1})));
%=============================================================================
% numeric-keyed maps still reject a char key
m = containers.Map(1, 2);
asserts.isfalse(isKey(m, ''));
%=============================================================================
