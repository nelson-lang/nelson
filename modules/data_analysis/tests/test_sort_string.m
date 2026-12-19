%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
A = ["A", "C", NaN, "E", "D"];
B = sort(A);
REF = ["A" "C" "D" "E" NaN];
asserts.isequal(B, REF);
%=============================================================================
B = sort(A, 'ascend');
REF = ["A" "C" "D" "E" NaN];
asserts.isequal(B, REF);
%=============================================================================
A = ["A", "C", NaN, "E", NaN, "D"];
B = sort(A, 'descend');
REF = [NaN, NaN, "E", "D", "C", "A"];
asserts.isequal(B, REF);
%=============================================================================
A = ["A", "C", NaN, "E", "D"];
B = sort(A, 'MissingPlacement', 'last');
REF = ["A" "C" "D" "E" NaN];
asserts.isequal(B, REF);
%=============================================================================
B = sort(A, 'MissingPlacement', 'first');
REF = [NaN, "A", "C", "D", "E"];
asserts.isequal(B, REF);
%=============================================================================
B = sort(A, 'MissingPlacement', 'auto');
REF = ["A" "C" "D" "E" NaN];
asserts.isequal(B, REF);
%=============================================================================
B = sort(A, 'ascend', 'MissingPlacement', 'last');
REF = ["A" "C" "D" "E" NaN];
asserts.isequal(B, REF);
%=============================================================================
B = sort(A, 'ascend', 'MissingPlacement', 'first');
REF = [NaN, "A", "C", "D", "E"];
asserts.isequal(B, REF);
%=============================================================================
B = sort(A, 'ascend', 'MissingPlacement', 'auto');
REF = ["A" "C" "D" "E" NaN];
asserts.isequal(B, REF);
%=============================================================================
B = sort(A, 'descend', 'MissingPlacement', 'last');
REF = ["E" "D" "C" "A" NaN];
asserts.isequal(B, REF);
%=============================================================================
B = sort(A, 'descend', 'MissingPlacement', 'first');
REF = [NaN, "E", "D", "C", "A"];
asserts.isequal(B, REF);
%=============================================================================
B = sort(A, 'descend', 'MissingPlacement', 'auto');
REF = [NaN, "E", "D", "C", "A"];
asserts.isequal(B, REF);
%=============================================================================
A = ["A", "C", NaN, "E", "D"];
B = sort(A');
REF = ["A" "C" "D" "E" NaN]';
asserts.isequal(B, REF);
%=============================================================================
B = sort(A', 'ascend');
REF = ["A" "C" "D" "E" NaN]';
asserts.isequal(B, REF);
%=============================================================================
A = ["A", "C", NaN, "E", NaN, "D"];
B = sort(A', 'descend');
REF = [NaN, NaN, "E", "D", "C", "A"]';
asserts.isequal(B, REF);
%=============================================================================
A = ["A", "C", NaN, "E", "D"];
B = sort(A', 'MissingPlacement', 'last');
REF = ["A" "C" "D" "E" NaN]';
asserts.isequal(B, REF);
%=============================================================================
B = sort(A', 'MissingPlacement', 'first');
REF = [NaN, "A", "C", "D", "E"]';
asserts.isequal(B, REF);
%=============================================================================
B = sort(A', 'MissingPlacement', 'auto');
REF = ["A" "C" "D" "E" NaN]';
asserts.isequal(B, REF);
%=============================================================================
A = ["A", NaN, "D"; "B", NaN, "C"; "F", "E", NaN];
B = sort(A, 'ascend');
REF = ["A", "E", "C";
  "B", NaN, "D";
  "F", NaN, NaN];
asserts.isequal(B, REF);
%=============================================================================
A = ["A", NaN, "D"; "B", NaN, "C"; "F", "E", NaN];
B = sort(A, 'ascend', 'MissingPlacement', 'last');
REF = ["A", "E", "C";
  "B", NaN, "D";
  "F", NaN, NaN];
asserts.isequal(B, REF);
%=============================================================================
A = ["A", NaN, "D"; "B", NaN, "C"; "F", "E", NaN];
B = sort(A, 'descend');
REF = ["F", NaN, NaN;
  "B", NaN, "D";
  "A", "E", "C"];
asserts.isequal(B, REF);
%=============================================================================
A = ["A", NaN, "D"; "B", NaN, "C"; "F", "E", NaN];
B = sort(A, 'MissingPlacement', 'first');
REF = ["A", NaN, NaN;
  "B", NaN, "C";
  "F", "E", "D"];
asserts.isequal(B, REF);
%=============================================================================
A = ["A", NaN, "D"; "B", NaN, "C"; "F", "E", NaN];
B = sort(A, 'MissingPlacement', 'last');
REF = ["A", "E", "C"
  "B", NaN, "D"
  "F", NaN, NaN];
asserts.isequal(B, REF);
%=============================================================================
A = ["A", NaN, "D"; "B", NaN, "C"; "F", "E", NaN];
B = sort(A, 'ascend', 'MissingPlacement', 'last');
REF = ["A", "E", "C"
  "B", NaN, "D"
  "F", NaN, NaN];
asserts.isequal(B, REF);
%=============================================================================
A = string({'Smith', 'Burns'; 'Jones', 'Matthews'; 'Peterson', 'Adams'});
B = sort(A, 'ascend');
REF = ["Jones", "Adams";
  "Peterson", "Burns";
  "Smith", "Matthews"];
asserts.isequal(B, REF);
%=============================================================================
A = string({'Smith', 'Burns'; 'Jones', 'Matthews'; 'Peterson', 'Adams'});
B = sort(A, 'descend');
REF = ["Smith", "Matthews";
  "Peterson", "Burns";
  "Jones", "Adams"];
asserts.isequal(B, REF);
%=============================================================================
A = ["A", "C", NaN, "E", "D"];
[B, I] = sort(A);
REF = [1 2 5 4 3];
asserts.isequal(I, REF);
%=============================================================================
A = ["A", NaN, "D"; "B", NaN, "C"; "F", "E", NaN];
[B, I] = sort(A, 'ascend', 'MissingPlacement', 'last');
REF = [1 3 2;
  2 1 1;
  3 2 3];
asserts.isequal(I, REF);
%=============================================================================
A = ["A", "C", NaN, "E", NaN, "D"];
[B, I] = sort(A, 'descend');
REF = [3, 5, 4, 6, 2, 1];
asserts.isequal(I, REF);
%=============================================================================
A = ["A", "C", NaN, "E", NaN, "D"];
[B, I] = sort(A, 'ascend');
REF = [1 2 6 4 3 5];
asserts.isequal(I, REF);
%=============================================================================
A = ["A", "C", NaN, "E", NaN, "D"];
[B, I] = sort(A, 'ascend', 'MissingPlacement', 'last');
REF = [1 2 6 4 3 5];
asserts.isequal(I, REF);
%=============================================================================
A = ["A", "C", NaN, "E", NaN, "D"];
[B, I] = sort(A, 'ascend', 'MissingPlacement', 'first');
REF = [3 5 1 2 6 4];
asserts.isequal(I, REF);
%=============================================================================
A = ["A", "C", NaN, "E", NaN, "D"];
[B, I] = sort(A, 'descend', 'MissingPlacement', 'first');
REF = [3 5 4 6 2 1];
asserts.isequal(I, REF);
%=============================================================================
A = ["A", "C"; NaN, "E"; NaN, "D"];
[B, I] = sort(A, 'descend', 'MissingPlacement', 'first');
REF = [2 2;
  3 3;
  1 1];
asserts.isequal(I, REF);
%=============================================================================
A = ["A", "C"; NaN, "E"; NaN, "D"];
[B, I] = sort(A, 'descend', 'MissingPlacement', 'last');
REF = [1 2;
  2 3;
  3 1];
asserts.isequal(I, REF);
%=============================================================================
emptyInputs = {strings(0, 0), strings(0, 3), strings(2, 0, 4)};
for k = 1:numel(emptyInputs)
  A = emptyInputs{k};

  B = sort(A);
  [C, I] = sort(A, 2, 'descend');

  asserts.isequal(class(B), 'string');
  asserts.isequal(class(C), 'string');
  asserts.isequal(class(I), 'double');
  asserts.isequal(size(B), size(A));
  asserts.isequal(size(C), size(A));
  asserts.isequal(size(I), size(A));
end
%=============================================================================
