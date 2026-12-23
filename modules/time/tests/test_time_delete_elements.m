%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% a literal [] deletes elements, another empty value does not
for A = {datetime(2020, 1, 1:3), hours(1:3), caldays(1:3)}
  A = A{1};
  REF = A([1 3]);
  B = A;
  B(2) = [];
  asserts.isequal(B, REF);
  B = A;
  B(:, 2) = [];
  asserts.isequal(B, REF);
  s = struct('a', A);
  s.a(2) = [];
  asserts.isequal(s.a, REF);
  c = {A};
  c{1}(2) = [];
  asserts.isequal(c{1}, REF);
  B = A;
  B(:) = [];
  asserts.istrue(isempty(B));
  asserts.isequal(class(B), class(A));
  asserts.istrue(assignFails(A, []));
  asserts.istrue(assignFails(A, zeros(1, 0)));
  asserts.istrue(fails(@() subsasgn(A, struct('type', '()', 'subs', {{2}}), [])));
  isError = false;
  try
    s = struct('a', A);
    e = [];
    s.a(2) = e;
  catch
    isError = true;
  end
  asserts.istrue(isError);
  asserts.isequal(s.a, A);
end
%=============================================================================
% the time of day keeps its precision
D = datetime(2020, 1, 1:3, 10, 20, 30.123);
E = D;
E(2) = [];
asserts.isequal(second(E), second(D([1 3])));
%=============================================================================
msg = _('Statement A(...) = [] can only contain one non-colon index.');
asserts.checkerror('D = datetime(2020, 1, 1:3); D(1, 2) = [];', msg);
%=============================================================================
function tf = assignFails(A, value)
  tf = false;
  try
    A(2) = value;
  catch
    tf = true;
  end
end
%=============================================================================
function tf = fails(f)
  tf = false;
  try
    f();
  catch
    tf = true;
  end
end
%=============================================================================
