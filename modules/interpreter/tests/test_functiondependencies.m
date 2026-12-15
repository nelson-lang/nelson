%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
source = ['function y = dependency_entry(x)' char(10) ...
  'y = local_helper(x) + sum(x);' char(10) 'f = @sum;' char(10) 'end' char(10) ...
  'function z = local_helper(v)' char(10) 'z = v;' char(10) 'end'];
[references, diagnostics, complete] = nelson.introspection.functiondependencies(source, 'Source', 'text', 'Trace', true);
assert_istrue(isstruct(references));
assert_istrue(isstruct(diagnostics));
assert_istrue(complete);
assert_isequal({references.Name}, {'local_helper', 'sum', 'sum'});
assert_isequal({references.Status}, {'resolved', 'resolved', 'resolved'});
assert_isequal({references.Kind}, {'callOrIndex', 'callOrIndex', 'functionHandle'});
assert_isequal({references.Origin}, {'body', 'body', 'body'});
assert_isequal(references(1).Kind, 'callOrIndex');
assert_isequal(references(1).Scope, 'dependency_entry');
assert_istrue(references(1).StartByte >= 0);
assert_istrue(references(1).EndByte > references(1).StartByte);
assert_isequal(references(1).QualifiedName, 'local_helper');
assert_isequal(references(1).FullPath, '<memory>');
assert_istrue(~isempty(references(2).FullPath));
assert_isequal(references(3).Name, 'sum');
assert_isequal(references(3).Kind, 'functionHandle');

ignoredOutputReferences = nelson.introspection.functiondependencies('[~, output_value] = size([1 2]);', ...
  'Source', 'text');
assert_isequal({ignoredOutputReferences.Name}, {'size'});
assert_istrue(~any(contains({ignoredOutputReferences.Name}, '__nelson_unused_output_')));

recursiveSource = ['function y = dependency_recursive(x)' char(10) ...
  'y = dependency_recursive(x);' char(10) 'end'];
recursiveReferences = nelson.introspection.functiondependencies(recursiveSource, 'Source', 'text');
assert_isequal(numel(recursiveReferences), 1);
assert_isequal(recursiveReferences.Name, 'dependency_recursive');
assert_isequal(recursiveReferences.Status, 'resolved');
assert_isequal(recursiveReferences.QualifiedName, 'dependency_recursive');

indexSource = ['function y = dependency_index(x)' char(10) ...
  'values = x;' char(10) 'y = values(1);' char(10) 'end'];
[indexReferences, indexDiagnostics, indexComplete] = nelson.introspection.functiondependencies(indexSource, 'Source', 'text');
assert_isequal({indexReferences.Name}, {'values'});
assert_isequal(indexReferences.Status, 'dynamic');
assert_istrue(~isempty(indexReferences.Reason));
assert_istrue(indexComplete);

methodSource = ['function y = dependency_method_scope(object)' char(10) ...
  'y = object.calculate(2);' char(10) 'end'];
methodReferences = nelson.introspection.functiondependencies(methodSource, 'Source', 'text');
assert_isequal(numel(methodReferences), 1);
assert_isequal(methodReferences.Name, 'calculate');
assert_isequal(methodReferences.Kind, 'methodCall');
assert_isequal(methodReferences.Status, 'dynamic');
assert_isequal(methodReferences.Scope, 'dependency_method_scope');
assert_istrue(methodReferences.StartByte >= 0);
assert_istrue(methodReferences.EndByte > methodReferences.StartByte);
assert_istrue(~isempty(methodReferences.Reason));

packagePath = [modulepath('interpreter', 'tests'), '/package_function_call'];
addpath(packagePath, '-begin');
wildcardImportSource = ['import Pkg.util.*' char(10) 'import lowerpkg.*' char(10) ...
  'y = twice(3);'];
wildcardImportReferences = nelson.introspection.functiondependencies(wildcardImportSource, 'Source', 'text');
assert_isequal(numel(wildcardImportReferences), 1);
assert_isequal(wildcardImportReferences.Name, 'twice');
assert_isequal(wildcardImportReferences.Status, 'resolved');
assert_isequal(wildcardImportReferences.QualifiedName, 'lowerpkg.twice');
assert_istrue(contains(wildcardImportReferences.FullPath, '+lowerpkg/twice.m'));

qualifiedPackageSource = 'y = lowerpkg.twice(3);';
qualifiedPackageReferences = nelson.introspection.functiondependencies(qualifiedPackageSource, 'Source', 'text');
assert_isequal(numel(qualifiedPackageReferences), 1);
assert_isequal(qualifiedPackageReferences.Kind, 'callOrIndex');
assert_isequal(qualifiedPackageReferences.Name, 'lowerpkg.twice');
assert_isequal(qualifiedPackageReferences.QualifiedName, 'lowerpkg.twice');
assert_isequal(qualifiedPackageReferences.Status, 'resolved');
assert_istrue(qualifiedPackageReferences.EndByte > qualifiedPackageReferences.StartByte);

shadowedImportSource = ['import lowerpkg.*' char(10) 'twice = 1;' char(10) ...
  'y = twice(3);'];
shadowedImportReferences = nelson.introspection.functiondependencies(shadowedImportSource, 'Source', 'text');
assert_isequal(numel(shadowedImportReferences), 1);
assert_isequal(shadowedImportReferences.Status, 'dynamic');
assert_isequal(shadowedImportReferences.Kind, 'callOrIndex');

explicitImportSource = ['function y = dependency_explicit_import_scope(x)' char(10) ...
  'import lowerpkg.twice' char(10) 'y = twice(x);' char(10) 'end'];
explicitImportReferences = nelson.introspection.functiondependencies(explicitImportSource, 'Source', 'text');
assert_isequal(numel(explicitImportReferences), 1);
assert_isequal(explicitImportReferences.Status, 'resolved');
assert_isequal(explicitImportReferences.QualifiedName, 'lowerpkg.twice');
rmpath(packagePath);

nestedSource = ['function y = dependency_outer_scope(x)' char(10) ...
  'y = dependency_inner_scope(x) + dependency_helper(x);' char(10) ...
  'function z = dependency_inner_scope(v)' char(10) ...
  'dependency_helper = v;' char(10) ...
  'z = dependency_helper(1);' char(10) ...
  'end' char(10) 'end' char(10) ...
  'function z = dependency_helper(v)' char(10) 'z = v;' char(10) 'end'];
nestedReferences = nelson.introspection.functiondependencies(nestedSource, 'Source', 'text');
outerReference = find(strcmp({nestedReferences.Scope}, 'dependency_outer_scope') & ...
  strcmp({nestedReferences.Name}, 'dependency_helper'));
nestedCall = find(strcmp({nestedReferences.Scope}, 'dependency_outer_scope') & ...
  strcmp({nestedReferences.Name}, 'dependency_inner_scope'));
innerReference = find(strcmp({nestedReferences.Scope}, 'dependency_inner_scope'));
assert_isequal(nestedReferences(outerReference).Status, 'resolved');
assert_isequal(nestedReferences(nestedCall).Status, 'resolved');
assert_isequal(nestedReferences(innerReference).Name, 'dependency_helper');
assert_isequal(nestedReferences(innerReference).Status, 'dynamic');

loopSource = ['function y = dependency_loop_scope()' char(10) ...
  'for dependency_loop_target = 1:2' char(10) ...
  'y = dependency_loop_target(1);' char(10) 'end' char(10) 'end' char(10) ...
  'function z = dependency_loop_target(v)' char(10) 'z = v;' char(10) 'end'];
loopReferences = nelson.introspection.functiondependencies(loopSource, 'Source', 'text');
loopReference = find(strcmp({loopReferences.Name}, 'dependency_loop_target'));
assert_isequal(loopReferences(loopReference).Status, 'dynamic');

global functiondependencies_default_marker
functiondependencies_default_marker = 0;
argumentsSource = ['function y = dependency_arguments(x)' char(10) ...
  'arguments' char(10) ...
  '  x {dependency_validator} = dependency_default_helper()' char(10) ...
  'end' char(10) 'y = x;' char(10) 'end' char(10) ...
  'function y = dependency_default_helper()' char(10) ...
  'global functiondependencies_default_marker' char(10) ...
  'functiondependencies_default_marker = functiondependencies_default_marker + 1;' char(10) ...
  'y = 1;' char(10) 'end' char(10) ...
  'function dependency_validator(x)' char(10) 'end'];
argumentReferences = nelson.introspection.functiondependencies(argumentsSource, 'Source', 'text');
defaultReference = find(strcmp({argumentReferences.Origin}, 'default'));
validatorReference = find(strcmp({argumentReferences.Origin}, 'validator'));
assert_isequal(argumentReferences(defaultReference).Name, 'dependency_default_helper');
assert_isequal(argumentReferences(defaultReference).Kind, 'callOrIndex');
assert_isequal(argumentReferences(defaultReference).Status, 'resolved');
assert_isequal(argumentReferences(defaultReference).Line, int32(3));
assert_isequal(argumentReferences(defaultReference).StartByte, int64(-1));
assert_isequal(argumentReferences(defaultReference).EndByte, int64(-1));
assert_isequal(argumentReferences(validatorReference).Name, 'dependency_validator');
assert_isequal(argumentReferences(validatorReference).Kind, 'validator');
assert_isequal(argumentReferences(validatorReference).Origin, 'validator');
assert_isequal(argumentReferences(validatorReference).Status, 'resolved');
assert_isequal(argumentReferences(validatorReference).Line, int32(3));
assert_isequal(functiondependencies_default_marker, 0);
clear global functiondependencies_default_marker

global functiondependencies_execution_marker
functiondependencies_execution_marker = 0;
nelson.introspection.functiondependencies('functiondependencies_execution_marker = 1;', 'Source', 'text');
assert_isequal(functiondependencies_execution_marker, 0);
clear global functiondependencies_execution_marker

classSource = ['classdef dependency_empty_class' char(10) ...
  'end'];
[classReferences, classDiagnostics, classComplete] = ...
  nelson.introspection.functiondependencies(classSource, 'Source', 'text');
assert_istrue(isempty(classReferences));
assert_istrue(isempty(classDiagnostics));
assert_istrue(classComplete);

classSource = ['classdef DependencyClass' char(10) 'properties' char(10) ...
  'Value (1,1) double {mustBeFinite} = sum([1 2])' char(10) 'end' char(10) ...
  'methods' char(10) 'function y = read(obj, x)' char(10) ...
  'y = abs(x);' char(10) 'end' char(10) 'end' char(10) 'end'];
[classReferences, classDiagnostics, classComplete] = ...
  nelson.introspection.functiondependencies(classSource, 'Source', 'text');
assert_istrue(classComplete);
assert_istrue(isempty(classDiagnostics));
assert_isequal({classReferences.Name}, {'sum', 'mustBeFinite', 'abs'});
assert_isequal({classReferences.Origin}, {'default', 'validator', 'body'});
assert_isequal({classReferences.Scope}, ...
  {'DependencyClass/Value', 'DependencyClass/Value', 'DependencyClass/read'});

assert_checkerror("nelson.introspection.functiondependencies('source', 'UnknownOption', true)", ...
  "Unknown nelson.introspection.functiondependencies option 'UnknownOption'.");
