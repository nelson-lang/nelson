%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 4-->
d = duration(1, 2, 3);
asserts.isequal(seconds(d), 3723);
d = duration('01:02:03');
asserts.isequal(seconds(d), 3723);
d = duration('1:02', 'InputFormat', 'mm:ss', 'Format', 'm');
asserts.isequal(seconds(d), 62);
d = duration([1 2 3; 4 5 6]);
asserts.isequal(seconds(d), [3723; 14706]);
d = hours([1 2 3; 4 5 6]);
asserts.isequal(numel(d), 6);
asserts.isequal(length(d), 3);
asserts.isequal(size(d), [2 3]);
[r, c] = size(d);
asserts.isequal([r c], [2 3]);
asserts.isequal(ndims(d), 2);
asserts.isequal(isrow(d), false);
asserts.isequal(iscolumn(d), false);
asserts.isequal(isvector(d), false);
asserts.isequal(hours(d(2, end)), 6);
%=============================================================================
% scalar multiplication and division (mtimes / mrdivide)
assert_isequal(seconds(hours(2) * 3), 6 * 3600);
assert_isequal(seconds(3 * hours(2)), 6 * 3600);
assert_isequal(hours(6) / hours(2), 3);
assert_isequal(seconds(hours(6) / 2), 3 * 3600);
%=============================================================================
% reduction and math overloads
d = hours([1 2 3 4 5]);
assert_isequal(hours(sum(d)), 15);
assert_isequal(hours(mean(d)), 3);
assert_isequal(hours(min(d)), 1);
assert_isequal(hours(max(d)), 5);
assert_isequal(hours(median(d)), 3);
assert_isequal(hours(cumsum(d)), [1 3 6 10 15]);
assert_isapprox(hours(std(d)), 1.5811388300841898, 1e-10);
assert_isequal(hours(abs(hours(-3))), 3);
assert_isequal(hours(max(hours(2), hours(5))), 5);
assert_isequal(minutes(round(minutes(90), 'hours')), 120);
assert_isequal(seconds(floor(seconds(2.7))), 2);
%=============================================================================
% mod and rem of two durations return a duration
assert_isequal(minutes(mod(minutes(90), minutes(60))), 30);
assert_isequal(hours(mod(hours(7), hours(3))), 1);
assert_isequal(minutes(rem(minutes(-90), minutes(60))), -30);
assert_isequal(class(mod(minutes(90), minutes(60))), 'duration');
% a number is a count of days
assert_isequal(hours(mod(hours(30), 1)), 6);
assert_isequal(hours(rem(1, hours(5))), 4);
assert_checkerror('mod(minutes(90), int8(5))', _('Duration operands expected.'));
%=============================================================================
d = seconds(1:4);
d(2) = [];
asserts.isequal(seconds(d), [1 3 4]);
%=============================================================================
% an empty or missing text is a NaN duration
for value = {'', '  ', "", string(missing), 'NaN', {''}}
  d = duration(value{1});
  assert_isequal(size(d), [1 1]);
  assert_istrue(isnan(d));
  d = seconds([1 2 3]);
  d(2) = value{1};
  assert_isequal(seconds(d), [1 NaN 3]);
end
assert_isequal(hours(duration(["" "01:00:00"])), [NaN 1]);
assert_isequal(hours(duration({'Inf', '-Inf'})), [Inf -Inf]);
d = seconds([1 2 3]);
d([1 3]) = '';
assert_isequal(seconds(d), [NaN 2 NaN]);
d(5) = '';
assert_isequal(seconds(d), [NaN 2 NaN 0 NaN]);
assert_checkerror('d = seconds([1 2 3]); d(2) = ''abc'';', sprintf(_('Failed to convert text to %s.'), 'duration'));
%=============================================================================
% a text is converted by comparisons and by the functions of two durations
D = seconds([1 2 3]);
for value = {"00:00:02", '00:00:02', {'00:00:02'}, '0:0:2'}
  v = value{1};
  assert_isequal(D == v, [false true false]);
  assert_isequal(D ~= v, [true false true]);
  assert_isequal(D < v, [true false false]);
  assert_isequal(v < D, [false false true]);
  assert_istrue(isequal(D(2), v));
end
for value = {'', "", string(missing), "NaN", {''}}
  v = value{1};
  assert_isequal(D == v, [false false false]);
  assert_isequal(D ~= v, [true true true]);
  assert_isequal(v >= D, [false false false]);
end
assert_isequal(D == ["00:00:01" "00:00:02" "x"], [true true false]);
assert_isequal(D < "Inf", [true true true]);
assert_istrue(isequal('00:00:02', D(2)));
assert_istrue(isequaln(duration(''), ''));
assert_istrue(isequal(D(1), 1 / 86400));
assert_isfalse(isequal(D, ''));
assert_isequal(seconds(min(D, "00:00:02")), [1 2 2]);
assert_isequal(seconds(max("00:00:02", D)), [2 2 3]);
assert_isequal(seconds(max(D, '')), [1 2 3]);
assert_isequal(seconds(max(D, [], 2)), 3);
assert_isequal(seconds(mod(D, "00:00:02")), [1 0 1]);
assert_isequal(seconds(rem(D, '00:00:02')), [1 0 1]);
assert_isequal(ismember(D, {'00:00:02', 'abc'}), [false true false]);
assert_isequal(ismember('00:00:02', D), true);
assert_isequal(seconds(union(D, "00:00:09")), [1 2 3 9]);
assert_isequal(seconds(setdiff(D, '00:00:01')), [2 3]);
assert_isequal(seconds(D(1):seconds(1):'00:00:03'), [1 2 3]);
% the default step is one day
assert_isequal(hours(hours(1):hours(50)), [1 25 49]);
assert_isequal(isbetween(D, '00:00:01', '00:00:02'), [true true false]);
msg = sprintf(_('Failed to convert text to %s.'), 'duration');
assert_checkerror('D = seconds(1); D == ''abc''', msg);
assert_checkerror('D = seconds(1); isequal(D, ''abc'')', msg);
assert_checkerror('D = seconds(1); D == {1}', _('Duration operands expected.'));
assert_checkerror('D = seconds(1); D == int8(1)', _('Duration operands expected.'));
assert_checkerror('[seconds(1) ["00:00:01" "x"]]', msg);
%=============================================================================
% an invalid text is NaN when another element is valid
assert_isequal(seconds(duration(["00:00:01" "x"])), [1 NaN]);
assert_checkerror('duration(["x" ""])', msg);
%=============================================================================
assert_isequal(size(duration({})), [0 0]);
assert_isequal(size(duration(strings(0, 1))), [0 1]);
assert_isequal(size(duration(zeros(0, 3))), [0 1]);
assert_checkerror('duration([])', _('Numeric duration input must be an N-by-3 matrix.'));
%=============================================================================
% missing: accepted as the second operand of max, min and of the set functions
D = seconds([1 2 3]);
assert_checkerror('max(missing, seconds(1))', _('Duration operands expected.'));
assert_checkerror('min(missing, seconds(1))', _('Duration operands expected.'));
assert_isequal(seconds(max(D, missing)), [1 2 3]);
assert_isequal(seconds(union(D, missing)), [1 2 3 NaN]);
assert_isequal(seconds(setdiff(D, missing)), [1 2 3]);
assert_isequal(ismember(D, missing), [false false false]);
%=============================================================================
