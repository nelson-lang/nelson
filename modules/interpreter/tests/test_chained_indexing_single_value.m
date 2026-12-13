%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
% A field or brace read followed by more indexing must give exactly one value:
% s(1:2).a(1) or c{1:2}(1) is an error, not an index into the first value.
%=============================================================================
WORK = [tempdir(), 'chained_index_', createGUID()];
mkdir(WORK);
fid = fopen([WORK, '/ChainedValue.m'], 'w');
fprintf(fid, '%s\n', 'classdef ChainedValue', '  properties', '    p = 0;', '  end', 'end');
fclose(fid);
fid = fopen([WORK, '/ChainedHandle.m'], 'w');
fprintf(fid, '%s\n', 'classdef ChainedHandle < handle', '  properties', '    p = 0;', ...
  '    s = struct(''q'', 0);', '    r = [];', '  end', '  methods', ...
  '    function v = twice(obj)', '      v = 2 * [obj.p];', '    end', '  end', 'end');
fclose(fid);
addpath(WORK);
%=============================================================================
msg = _('Indexing followed by further indexing must produce exactly one value.');
id = 'Nelson:interpreter:chainedIndexingSingleValue';
s = struct('a', {[7 70], [8 80], [9 90]});
t.s = s;
c = {[1 2], [3 4]};
u = struct('b', {struct('x', 1), struct('x', 2)});
e = s([]);
o = [ChainedValue, ChainedValue];
o(2).p = [4 40];
%=============================================================================
% Several values, or none, before more indexing.
asserts.checkerror('s(1:2).a(1)', msg, id);
asserts.checkerror('s(1:2).a(1);', msg, id);
asserts.checkerror('x = s(1:2).a(1);', msg, id);
asserts.checkerror('s.a(1)', msg, id);
asserts.checkerror('t.s(1:2).a(1)', msg, id);
asserts.checkerror('t.s.a(2)', msg, id);
asserts.checkerror('s(1:2).a{1}', msg, id);
asserts.checkerror('s(1:2).(''a'')(1)', msg, id);
asserts.checkerror('s(1:2).a(end)', msg, id);
asserts.checkerror('u.b.x', msg, id);
asserts.checkerror('x = u.b.x;', msg, id);
asserts.checkerror('e.a(1)', msg, id);
asserts.checkerror('[s(1:2).a(1)]', msg, id);
asserts.checkerror('numel(s(1:2).a(1))', msg, id);
asserts.checkerror('c{1:2}(1)', msg, id);
asserts.checkerror('x = c{1:2}{1};', msg, id);
asserts.checkerror('o(1:2).p(1)', msg, id);
asserts.checkerror('x = o.p(1);', msg, id);
f = @(k) s(k).a(1);
asserts.checkerror('f(1:2)', msg, id);
asserts.checkerror('eval(''u.b.x'')', msg, id);
asserts.checkerror('eval(''x = s.a(1);'')', msg, id);
%=============================================================================
% One value before more indexing still works.
asserts.isequal(s(2).a(1), 8);
asserts.isequal(s(1).a(end), 70);
asserts.isequal(t.s(2).a(2), 80);
asserts.isequal(u(2).b.x, 2);
asserts.isequal(c{2}(1), 3);
k = 2;
asserts.isequal(s(k).a(2), 80);
asserts.isequal(c{k}(2), 4);
asserts.isequal(s(2).('a')(1), 8);
asserts.isequal(o(2).p(2), 40);
asserts.isequal(f(3), 9);
asserts.isequal(eval('u(2).b.x'), 2); %#ok<NLS0022>
%=============================================================================
% A list that is not indexed further is still a comma-separated list.
asserts.isequal([c{1:2}], [1 2 3 4]);
asserts.isequal([s(1:2).a], [7 70 8 80]);
% also when eval compiles a name it does not know yet
asserts.isequal(eval('[s.a]'), [7 70 8 80, 9 90]); %#ok<NLS0022>
asserts.isequal(eval('numel([s(1:2).a])'), 4); %#ok<NLS0022>
%=============================================================================
% Handle object arrays follow the same rule.
h = [ChainedHandle, ChainedHandle];
h(1).p = [1 10];
h(2).p = [2 20];
h(1).s = struct('q', 5);
h(2).s = struct('q', 6);
hh = [ChainedHandle, ChainedHandle];
hh(1).r = ChainedHandle;
hh(2).r = ChainedHandle;
hh(2).r.p = 8;
he = ChainedHandle.empty();
asserts.checkerror('h(1:2).p(1)', msg, id);
asserts.checkerror('x = h.p(1);', msg, id);
asserts.checkerror('h.s.q', msg, id);
asserts.checkerror('x = hh.r.p;', msg, id);
asserts.checkerror('h(1:2).(''p'')(1)', msg, id);
asserts.checkerror('h.p{1}', msg, id);
asserts.checkerror('x = he.p(1);', msg, id);
asserts.checkerror('q = {h}; q{1}.p(1)', msg, id);
g = @(k) h(k).p(1);
asserts.checkerror('g(1:2)', msg, id);
asserts.isequal(h(2).p(2), 20);
asserts.isequal(hh(2).r.p, 8);
asserts.isequal(h(2).('p')(1), 2);
asserts.isequal(g(2), 2);
asserts.isequal([h.p], [1 10 2 20]);
asserts.isequal(eval('[h.p]'), [1 10 2 20]); %#ok<NLS0022>
asserts.isequal(h.twice(), [2 20 4 40]);
%=============================================================================
rmpath(WORK);
clear o h hh he g ChainedValue ChainedHandle
rmdir(WORK, 's');
%=============================================================================
