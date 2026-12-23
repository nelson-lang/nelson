%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
[total, count, k] = branches(100, 40);
asserts.isequal([total, count, k], [sum(1:40) - sum(41:100), 60, 100]);
[total, count] = branches(100, NaN);
asserts.isequal([total, count], [-5050, 100]);
[total, count] = branches(single(100), 40);
asserts.isequal(double([total, count]), [sum(1:40) - sum(41:100), 60]);
asserts.isequal(comparisons(1:4), [600, 700, 700, 800, 100, 1900]);
[total, k] = stopped(50);
asserts.isequal([total, k], [sum(setdiff(1:50, 3:3:50)), 51]);
[total, k] = stopped(5000);
asserts.isequal(k, 1000);
% a variable set under a condition is undefined until the branch runs
asserts.isequal(setLate(40), 38);
asserts.checkerror('setTooLate(40)', _('Undefined variable: previous'));
[a, b] = changedClass(60);
asserts.isequal(a, [60, 60]);
asserts.isequal(b, sum(1:60) * 2);
% the same random programs in a for loop and in a while loop
previousRng = rng();
cleanupRng = onCleanup(@() rng(previousRng));
rng(2718);
directory = tempname();
mkdir(directory);
cleanupDirectory = onCleanup(@() rmdir(directory, 's'));
addpath(directory);
cleanupPath = onCleanup(@() rmpath(directory));
for sample = 1:25
  body = randomBlock(3);
  names = {sprintf('scalar_branch_for_%d', sample), sprintf('scalar_branch_while_%d', sample)};
  heads = {'for k = 1:70', 'k = 0; while k < 70, k = k + 1;'};
  for form = 1:2
    code = [{['function out = ', names{form}, '()']}, ...
      {'r1 = 1; r2 = 2; r3 = -3; r4 = 0.5; r5 = 4;'}, heads(form), body, ...
      {'end', 'out = [r1, r2, r3, r4, r5, k];', 'end'}];
    filewrite([directory, '/', names{form}, '.m'], strjoin(code, sprintf('\n')));
  end
  rehash();
  asserts.isequal(feval(names{1}), feval(names{2}));
end
%=============================================================================
function [total, count, k] = branches(n, limit)
  total = 0;
  count = 0;
  for k = 1:n
    if k <= limit
      total = total + k * 1;
    else
      total = total - k;
      count = count + 1;
    end
  end
end
%=============================================================================
function r = comparisons(v)
  a = 0; b = 0; c = 0; d = 0; e = 0; f = 0;
  for k = 1:400
    m = k - 4 * v(1);
    if m < 197, a = a + 3; end
    if m <= 346, b = b + 2; end
    if m > 46, c = c + 2; end
    if m >= -3, d = d + 2; end
    if m == 5, e = e + 100; end
    if m ~= 5, f = f + 5; elseif k > 0, f = f - 95; end
  end
  r = [a - 0, b, c, d, e, f];
end
%=============================================================================
function [total, k] = stopped(n)
  total = 0;
  limit = 1000;
  step = 3;
  next = step;
  for k = 1:n
    if k == next
      next = next + step;
      continue
    end
    if k == limit
      break
    end
    total = total + k;
  end
  if k < limit
    k = k + 1;
  end
end
%=============================================================================
function r = setLate(n)
  r = 0;
  for k = 1:n
    if k > 2
      r = r + previous;
    end
    previous = 1;
  end
end
%=============================================================================
function r = setTooLate(n)
  r = 0;
  for k = 1:n
    if k > n
      previous = 1;
    end
    r = r + previous;
  end
end
%=============================================================================
function [a, b] = changedClass(n)
  a = 0;
  b = 0;
  for k = 1:n
    b = b + k * 2;
    if k > 1
      a = k;
    end
  end
  a = [a, k];
end
%=============================================================================
function lines = randomBlock(depth)
  operators = {'+', '-', '*'};
  comparisonNames = {'<', '<=', '>', '>=', '==', '~='};
  lines = {};
  for statement = 1:3
    lines{end + 1} = sprintf('r%d = (r%d %s r%d) / 2;', randi(5), randi(5), ...
      operators{randi(3)}, randi(5));
    lines{end + 1} = sprintf('r%d = r%d + r%d * %d;', randi(5), randi(5), randi(5), randi(3) - 2);
    if depth > 0
      lines{end + 1} = sprintf('if r%d %s r%d', randi(5), comparisonNames{randi(6)}, randi(5));
      lines = [lines, randomBlock(depth - 1)];
      if randi(2) == 1
        lines{end + 1} = 'else';
        lines{end + 1} = sprintf('r%d = k;', randi(5));
      end
      lines{end + 1} = 'end';
    end
  end
end
%=============================================================================
