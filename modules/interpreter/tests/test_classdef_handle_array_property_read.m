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
% Reading a property of an array of handle objects gives one value per element.
%=============================================================================
WORK = [tempdir(), 'handle_array_read_', createGUID()];
mkdir(WORK);
files = {
  'HArrProbe.m', {'classdef HArrProbe < handle', '  properties', '    p = 0;', '  end', ...
                  '  properties (SetAccess = private)', '    q = 5;', '  end', ...
                  '  properties (Dependent)', '    twice', '  end', '  methods', ...
                  '    function value = get.twice(obj)', '      value = obj.p * 2;', '    end', ...
                  '    function n = count(obj)', '      n = numel(obj);', '    end', '  end', 'end'};
  'hArrInFunction.m', {'function r = hArrInFunction(h)', '  h.p;', '  r = ans;', 'end'};
};
for k = 1:size(files, 1)
  fid = fopen([WORK, '/', files{k, 1}], 'w');
  fprintf(fid, '%s\n', files{k, 2}{:});
  fclose(fid);
end
addpath(WORK);
%=============================================================================
h = [HArrProbe, HArrProbe];
h(2).p = 6;
asserts.isequal([h.p], [0 6]);
x = h.p;
asserts.isequal(x, 0);
clear ans
h.p;
asserts.isequal(ans, 6);
clear ans
R = evalc('h.p');
asserts.isequal(numel(strfind(R, 'ans =')), 2);
asserts.isequal(ans, 6);
asserts.isequal({h.p}, {0, 6});
asserts.isequal([h.('p')], [0 6]);
clear ans
h.('p');
asserts.isequal(ans, 6);
asserts.isequal(hArrInFunction(h), 6);
%=============================================================================
% attributed and dependent properties, and a method taking the whole array
asserts.isequal([h.q], [5 5]);
asserts.isequal([h.twice], [0 12]);
asserts.isequal(h.count, 2);
% values are read from the shared objects, in column-major order
alias = h(1);
alias.p = 3;
asserts.isequal([h.p], [3 6]);
c = [HArrProbe; HArrProbe; HArrProbe];
c(3).p = 'z';
asserts.isequal({c.p}, {0, 0, 'z'});
%=============================================================================
% an empty array gives an empty list
he = HArrProbe.empty();
asserts.istrue(isempty([he.p]));
asserts.istrue(isempty({he.p}));
clear ans
he.p;
asserts.isfalse(isvar('ans'));
R = evalc('he.p');
asserts.isequal(R, '');
asserts.isfalse(isvar('ans'));
% one value is needed but the empty array gives none
msg = '';
try
  x = he.p;
catch err
  msg = err.message;
end
asserts.isequal(msg, _('Empty expression!'));
msg = '';
try
  y = he.('p') + 1;
catch err
  msg = err.message;
end
asserts.isequal(msg, _('Empty expression!'));
asserts.checkerror('x = he.p;', _('Empty expression!'));
asserts.checkerror('[x, y] = he.p;', ...
  _('Insufficient number of outputs from right hand side of equal sign to satisfy assignment.'));
%=============================================================================
rmpath(WORK);
clear h x y msg err alias c he HArrProbe
rmdir(WORK, 's');
%=============================================================================
