PPX compile-time error snapshots.

Each case feeds an invalid [%shader.*| ... |}] payload through
./ppx_cli.exe (the shaders_ppx rewriter) and snapshots the located
compiler error.  All cases must exit non-zero with a "shader:" message.

Assigning to an attribute is rejected (attributes are inputs).

  $ cat > c1.ml <<'EOF'
  > let _ = [%shader.vertex {| attribute a : vec3; void { a = vec3(0.0,0.0,0.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c1.ml
  File "c1.ml", line 1, characters 54-55:
  1 | let _ = [%shader.vertex {| attribute a : vec3; void { a = vec3(0.0,0.0,0.0); } |}];;
                                                            ^
  Error: shader: cannot assign to attribute "a"
  [2]

Assigning to a fragment-stage varying is rejected.

  $ cat > c2.ml <<'EOF'
  > let _ = [%shader.fragment {| varying v : vec3; output o : vec4; void { v = vec3(0.0,0.0,0.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c2.ml
  File "c2.ml", line 1, characters 71-72:
  1 | let _ = [%shader.fragment {| varying v : vec3; output o : vec4; void { v = vec3(0.0,0.0,0.0); } |}];;
                                                                             ^
  Error: shader: cannot assign to fragment varying "v"
  [2]

Unbound identifiers in expressions are rejected.

  $ cat > c3.ml <<'EOF'
  > let _ = [%shader.vertex {| attribute position : vec3; void { gl_Position = vec4(position, bogus); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c3.ml
  File "c3.ml", line 1, characters 90-95:
  1 | let _ = [%shader.vertex {| attribute position : vec3; void { gl_Position = vec4(position, bogus); } |}];;
                                                                                                ^^^^^
  Error: shader: unbound identifier "bogus"
  [2]

Binary operators on mismatched types are rejected.

  $ cat > c4.ml <<'EOF'
  > let _ = [%shader.vertex {| attribute position : vec3; uniform t : float; void { gl_Position = vec4(position + t, 1.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c4.ml
  File "c4.ml", line 1, characters 108-109:
  1 | let _ = [%shader.vertex {| attribute position : vec3; uniform t : float; void { gl_Position = vec4(position + t, 1.0); } |}];;
                                                                                                                  ^
  Error: shader: unsupported operator + on these types
  [2]

'attribute' declarations are only valid in vertex shaders.

  $ cat > c5.ml <<'EOF'
  > let _ = [%shader.fragment {| attribute a : vec3; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c5.ml
  File "c5.ml", line 1, characters 39-40:
  1 | let _ = [%shader.fragment {| attribute a : vec3; void { } |}];;
                                             ^
  Error: shader: 'attribute' is only valid in a vertex shader
  [2]

'output' declarations are only valid in fragment shaders.

  $ cat > c6.ml <<'EOF'
  > let _ = [%shader.vertex {| output o : vec4; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c6.ml
  File "c6.ml", line 1, characters 34-35:
  1 | let _ = [%shader.vertex {| output o : vec4; void { } |}];;
                                        ^
  Error: shader: 'output' is only valid in a fragment shader
  [2]

Unknown type names are rejected.

  $ cat > c7.ml <<'EOF'
  > let _ = [%shader.vertex {| uniform x : bogus; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c7.ml
  File "c7.ml", line 1, characters 39-44:
  1 | let _ = [%shader.vertex {| uniform x : bogus; void { } |}];;
                                             ^^^^^
  Error: shader: unknown type "bogus"
  [2]

The gl_ prefix is reserved for built-ins.

  $ cat > c8.ml <<'EOF'
  > let _ = [%shader.vertex {| uniform gl_Foo : float; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c8.ml
  File "c8.ml", line 1, characters 35-41:
  1 | let _ = [%shader.vertex {| uniform gl_Foo : float; void { } |}];;
                                         ^^^^^^
  Error: shader: "gl_Foo" is reserved
  [2]

Assignment to an undeclared variable is rejected.

  $ cat > c9.ml <<'EOF'
  > let _ = [%shader.vertex {| uniform u : float; void { zzz = 1.0; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c9.ml
  File "c9.ml", line 1, characters 53-56:
  1 | let _ = [%shader.vertex {| uniform u : float; void { zzz = 1.0; } |}];;
                                                           ^^^
  Error: shader: assignment to undeclared "zzz"
  [2]

Assigning to a vertex-stage output is allowed, but fragment varyings
are never assignable (checked again with a different payload shape).

  $ cat > c10.ml <<'EOF'
  > let _ = [%shader.fragment {| varying v : vec3; void { v = vec3(0.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c10.ml
  File "c10.ml", line 1, characters 54-55:
  1 | let _ = [%shader.fragment {| varying v : vec3; void { v = vec3(0.0); } |}];;
                                                            ^
  Error: shader: cannot assign to fragment varying "v"
  [2]

A local declaration whose initializer has the wrong type is rejected.

  $ cat > c11.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float t = vec3(1.0, 2.0, 3.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c11.ml
  File "c11.ml", line 1, characters 42-43:
  1 | let _ = [%shader.fragment {| void { float t = vec3(1.0, 2.0, 3.0); } |}];;
                                                ^
  Error: shader: type mismatch in declaration of "t": declared float, got vec3
  [2]

Component-wise multiplication requires matching vector widths.

  $ cat > c12.ml <<'EOF'
  > let _ = [%shader.fragment {| void { vec3 a = vec3(1.0, 2.0, 3.0); vec3 b = a * vec2(1.0, 2.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c12.ml
  File "c12.ml", line 1, characters 77-78:
  1 | let _ = [%shader.fragment {| void { vec3 a = vec3(1.0, 2.0, 3.0); vec3 b = a * vec2(1.0, 2.0); } |}];;
                                                                                   ^
  Error: shader: unsupported operator * on these types
  [2]

Vectors do not support ordering comparisons.

  $ cat > c13.ml <<'EOF'
  > let _ = [%shader.fragment {| void { vec3 a = vec3(1.0, 2.0, 3.0); bool b = a < a; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c13.ml
  File "c13.ml", line 1, characters 77-78:
  1 | let _ = [%shader.fragment {| void { vec3 a = vec3(1.0, 2.0, 3.0); bool b = a < a; } |}];;
                                                                                   ^
  Error: shader: unsupported operator < on these types
  [2]

Vectors do not support equality comparisons.

  $ cat > c14.ml <<'EOF'
  > let _ = [%shader.fragment {| void { vec3 a = vec3(1.0, 2.0, 3.0); bool b = a == a; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c14.ml
  File "c14.ml", line 1, characters 77-79:
  1 | let _ = [%shader.fragment {| void { vec3 a = vec3(1.0, 2.0, 3.0); bool b = a == a; } |}];;
                                                                                   ^^
  Error: shader: unsupported operator == on these types
  [2]

Unary minus requires a numeric operand.

  $ cat > c15.ml <<'EOF'
  > let _ = [%shader.fragment {| void { bool b = -(1.0 < 2.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c15.ml
  File "c15.ml", line 1, characters 45-46:
  1 | let _ = [%shader.fragment {| void { bool b = -(1.0 < 2.0); } |}];;
                                                   ^
  Error: shader: unsupported unary operator - on this type
  [2]

Logical negation requires a bool operand.

  $ cat > c16.ml <<'EOF'
  > let _ = [%shader.fragment {| void { bool b = !1.0; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c16.ml
  File "c16.ml", line 1, characters 45-46:
  1 | let _ = [%shader.fragment {| void { bool b = !1.0; } |}];;
                                                   ^
  Error: shader: unsupported unary operator ! on this type
  [2]

Duplicate local names in the same scope are rejected.

  $ cat > c17.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float t = 1.0; float t = 2.0; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c17.ml
  File "c17.ml", line 1, characters 57-58:
  1 | let _ = [%shader.fragment {| void { float t = 1.0; float t = 2.0; } |}];;
                                                               ^
  Error: shader: duplicate local variable "t"
  [2]

Helpers cannot read stage inputs; they must be passed as parameters.

  $ cat > c18.ml <<'EOF'
  > let _ = [%shader.fragment {| varying v : vec3; float f() { return v.x; } void { frag_color = vec4(f(), 0.0, 0.0, 1.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c18.ml
  File "c18.ml", line 1, characters 66-67:
  1 | let _ = [%shader.fragment {| varying v : vec3; float f() { return v.x; } void { frag_color = vec4(f(), 0.0, 0.0, 1.0); } |}];;
                                                                        ^
  Error: shader: "v" cannot be read inside a helper function; pass it as a
         parameter
  [2]

frag_coord() cannot be used inside a helper.

  $ cat > c19.ml <<'EOF'
  > let _ = [%shader.fragment {| vec4 f() { return frag_coord(); } void { frag_color = f(); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c19.ml
  File "c19.ml", line 1, characters 47-57:
  1 | let _ = [%shader.fragment {| vec4 f() { return frag_coord(); } void { frag_color = f(); } |}];;
                                                     ^^^^^^^^^^
  Error: shader: frag_coord() cannot be used inside a helper function; pass it
         as a parameter
  [2]

Helper calls check argument counts.

  $ cat > c20.ml <<'EOF'
  > let _ = [%shader.fragment {| float add(float a, float b) { return a + b; } void { float x = add(1.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c20.ml
  File "c20.ml", line 1, characters 92-95:
  1 | let _ = [%shader.fragment {| float add(float a, float b) { return a + b; } void { float x = add(1.0); } |}];;
                                                                                                  ^^^
  Error: shader: add expects 2 argument(s), got 1
  [2]

Helper calls check argument types.

  $ cat > c21.ml <<'EOF'
  > let _ = [%shader.fragment {| float add(float a, float b) { return a + b; } void { float x = add(1.0, vec3(1.0)); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c21.ml
  File "c21.ml", line 1, characters 92-95:
  1 | let _ = [%shader.fragment {| float add(float a, float b) { return a + b; } void { float x = add(1.0, vec3(1.0)); } |}];;
                                                                                                  ^^^
  Error: shader: add: argument type mismatch: expected float, got vec3
  [2]

Return expressions must match the helper's return type.

  $ cat > c22.ml <<'EOF'
  > let _ = [%shader.fragment {| float f() { return vec3(1.0, 2.0, 3.0); } void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c22.ml
  File "c22.ml", line 1, characters 41-47:
  1 | let _ = [%shader.fragment {| float f() { return vec3(1.0, 2.0, 3.0); } void { } |}];;
                                               ^^^^^^
  Error: shader: return type mismatch: expected float, got vec3
  [2]

return; is only valid in void helpers.

  $ cat > c23.ml <<'EOF'
  > let _ = [%shader.fragment {| float f() { return; } void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c23.ml
  File "c23.ml", line 1, characters 41-47:
  1 | let _ = [%shader.fragment {| float f() { return; } void { } |}];;
                                               ^^^^^^
  Error: shader: return; is only valid in a void helper
  [2]

return is only valid inside helper bodies.

  $ cat > c24.ml <<'EOF'
  > let _ = [%shader.fragment {| void { return; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c24.ml
  File "c24.ml", line 1, characters 36-42:
  1 | let _ = [%shader.fragment {| void { return; } |}];;
                                          ^^^^^^
  Error: shader: return is only valid inside a helper function
  [2]

Helper parameters are immutable.

  $ cat > c25.ml <<'EOF'
  > let _ = [%shader.fragment {| void f(float x) { x = 1.0; } void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c25.ml
  File "c25.ml", line 1, characters 47-48:
  1 | let _ = [%shader.fragment {| void f(float x) { x = 1.0; } void { } |}];;
                                                     ^
  Error: shader: cannot assign to parameter "x"
  [2]

Duplicate helper names are rejected.

  $ cat > c26.ml <<'EOF'
  > let _ = [%shader.fragment {| float f() { return 1.0; } float f() { return 2.0; } void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c26.ml
  File "c26.ml", line 1, characters 61-62:
  1 | let _ = [%shader.fragment {| float f() { return 1.0; } float f() { return 2.0; } void { } |}];;
                                                                   ^
  Error: shader: duplicate function "f"
  [2]

Void helpers cannot be used as expressions.

  $ cat > c27.ml <<'EOF'
  > let _ = [%shader.fragment {| void f() { } void { float x = f(); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c27.ml
  File "c27.ml", line 1, characters 59-60:
  1 | let _ = [%shader.fragment {| void f() { } void { float x = f(); } |}];;
                                                                 ^
  Error: shader: f returns void; call it as a statement
  [2]

Statement-position calls must name a declared helper.

  $ cat > c28.ml <<'EOF'
  > let _ = [%shader.fragment {| void { bogus(1.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c28.ml
  File "c28.ml", line 1, characters 36-41:
  1 | let _ = [%shader.fragment {| void { bogus(1.0); } |}];;
                                          ^^^^^
  Error: shader: "bogus" is not a declared helper function
  [2]

'break' outside a loop is rejected.

  $ cat > c29.ml <<'EOF'
  > let _ = [%shader.fragment {| void { break; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c29.ml
  File "c29.ml", line 1, characters 36-41:
  1 | let _ = [%shader.fragment {| void { break; } |}];;
                                          ^^^^^
  Error: shader: break is only valid inside a loop
  [2]

'continue' outside a loop is rejected.

  $ cat > c30.ml <<'EOF'
  > let _ = [%shader.fragment {| void { continue; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c30.ml
  File "c30.ml", line 1, characters 36-44:
  1 | let _ = [%shader.fragment {| void { continue; } |}];;
                                          ^^^^^^^^
  Error: shader: continue is only valid inside a loop
  [2]

'break' inside a helper function is rejected (helpers have no loop context).

  $ cat > c31.ml <<'EOF'
  > let _ = [%shader.fragment {| void f() { break; } void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c31.ml
  File "c31.ml", line 1, characters 40-45:
  1 | let _ = [%shader.fragment {| void f() { break; } void { } |}];;
                                              ^^^^^
  Error: shader: break is only valid inside a loop
  [2]

Non-scalar for-loop variables are rejected.

  $ cat > c32.ml <<'EOF'
  > let _ = [%shader.fragment {| void { for (vec3 i = vec3(0.0); i < 1.0; i++) { } } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c32.ml
  File "c32.ml", line 1, characters 36-39:
  1 | let _ = [%shader.fragment {| void { for (vec3 i = vec3(0.0); i < 1.0; i++) { } } |}];;
                                          ^^^
  Error: shader: for-loop variable must be int or float
  [2]

Assign-form for-headers (without a declaration) are rejected.

  $ cat > c33.ml <<'EOF'
  > let _ = [%shader.fragment {| void { int i = 0; for (i = 0; i < 3; i++) { } } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c33.ml
  File "c33.ml", line 1, characters 52-53:
  1 | let _ = [%shader.fragment {| void { int i = 0; for (i = 0; i < 3; i++) { } } |}];;
                                                          ^
  Error: shader: for requires a declaration, e.g. 'for (int i = 0; i < n; i++)'
  [2]

'++'/'--' on non-scalar variables are rejected.

  $ cat > c34.ml <<'EOF'
  > let _ = [%shader.fragment {| void { vec3 v = vec3(0.0); v++; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c34.ml
  File "c34.ml", line 1, characters 56-57:
  1 | let _ = [%shader.fragment {| void { vec3 v = vec3(0.0); v++; } |}];;
                                                              ^
  Error: shader: ++/-- only valid on int or float variables, got vec3
  [2]

'while' conditions must have type bool.

  $ cat > c35.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float x = 1.0; while (x) { x += 1.0; } } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c35.ml
  File "c35.ml", line 1, characters 51-56:
  1 | let _ = [%shader.fragment {| void { float x = 1.0; while (x) { x += 1.0; } } |}];;
                                                         ^^^^^
  Error: shader: while condition must have type bool
  [2]

Compound assigns keep strict literal typing (float += int literal fails).

  $ cat > c36.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float x = 1.0; x += 1; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c36.ml
  File "c36.ml", line 1, characters 51-52:
  1 | let _ = [%shader.fragment {| void { float x = 1.0; x += 1; } |}];;
                                                         ^
  Error: shader: unsupported operator + on these types
  [2]

Swizzle writes with duplicate components are rejected (illegal in GLSL
and WGSL).

  $ cat > c37.ml <<'EOF'
  > let _ = [%shader.fragment {| output o : vec4; void { vec3 c = vec3(0.0); c.xx = vec2(1.0,2.0); o = vec4(0.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c37.ml
  File "c37.ml", line 1, characters 73-74:
  1 | let _ = [%shader.fragment {| output o : vec4; void { vec3 c = vec3(0.0); c.xx = vec2(1.0,2.0); o = vec4(0.0); } |}];;
                                                                               ^
  Error: shader: swizzle .xx writes the same component twice
  [2]

Swizzle writes to attributes are rejected.

  $ cat > c38.ml <<'EOF'
  > let _ = [%shader.vertex {| attribute a : vec3; void { a.x = 1.0; gl_Position = vec4(0.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c38.ml
  File "c38.ml", line 1, characters 54-55:
  1 | let _ = [%shader.vertex {| attribute a : vec3; void { a.x = 1.0; gl_Position = vec4(0.0); } |}];;
                                                            ^
  Error: shader: cannot assign to attribute "a"
  [2]

Swizzle writes to fragment varyings are rejected.

  $ cat > c39.ml <<'EOF'
  > let _ = [%shader.fragment {| varying v : vec3; output o : vec4; void { v.z = 1.0; o = vec4(0.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c39.ml
  File "c39.ml", line 1, characters 71-72:
  1 | let _ = [%shader.fragment {| varying v : vec3; output o : vec4; void { v.z = 1.0; o = vec4(0.0); } |}];;
                                                                             ^
  Error: shader: cannot assign to fragment varying "v"
  [2]

Swizzle components outside the vector width are rejected.

  $ cat > c40.ml <<'EOF'
  > let _ = [%shader.fragment {| output o : vec4; void { vec3 c = vec3(0.0); c.w = 1.0; o = vec4(0.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c40.ml
  File "c40.ml", line 1, characters 73-74:
  1 | let _ = [%shader.fragment {| output o : vec4; void { vec3 c = vec3(0.0); c.w = 1.0; o = vec4(0.0); } |}];;
                                                                               ^
  Error: shader: .w is out of range for vec3
  [2]

Scalar compound assigns on multi-component swizzles are rejected
(vec + float is not a GLSL operator; only * and / allow scalars).

  $ cat > c41.ml <<'EOF'
  > let _ = [%shader.fragment {| output o : vec4; void { vec3 c = vec3(0.0); c.xy += 1.0; o = vec4(0.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c41.ml
  File "c41.ml", line 1, characters 73-74:
  1 | let _ = [%shader.fragment {| output o : vec4; void { vec3 c = vec3(0.0); c.xy += 1.0; o = vec4(0.0); } |}];;
                                                                               ^
  Error: shader: swizzle .xy += has incompatible operand type float
  [2]

Swizzle writes to stage globals inside helper functions are rejected.

  $ cat > c42.ml <<'EOF'
  > let _ = [%shader.vertex {| varying v : vec3; attribute position : vec3; void bump() { v.y = 1.0; } void { bump(); v = vec3(0.0); gl_Position = vec4(0.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c42.ml
  File "c42.ml", line 1, characters 86-87:
  1 | let _ = [%shader.vertex {| varying v : vec3; attribute position : vec3; void bump() { v.y = 1.0; } void { bump(); v = vec3(0.0); gl_Position = vec4(0.0); } |}];;
                                                                                            ^
  Error: shader: cannot assign to "v" inside a helper function; pass it as a
         parameter
  [2]

Array constructor arity must match the declared size.

  $ cat > c43.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float w[2] = float[2](1.0, 2.0, 3.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c43.ml
  File "c43.ml", line 1, characters 49-54:
  1 | let _ = [%shader.fragment {| void { float w[2] = float[2](1.0, 2.0, 3.0); } |}];;
                                                       ^^^^^
  Error: shader: array constructor expects 2 argument(s), got 3
  [2]

Array indices must have type int.

  $ cat > c44.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float w[2] = float[2](1.0, 2.0); float x = w[0.5]; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c44.ml
  File "c44.ml", line 1, characters 80-81:
  1 | let _ = [%shader.fragment {| void { float w[2] = float[2](1.0, 2.0); float x = w[0.5]; } |}];;
                                                                                      ^
  Error: shader: array index must have type int, got float
  [2]

Array constructor elements must match the element type.

  $ cat > c45.ml <<'EOF'
  > let _ = [%shader.fragment {| void { int w[2] = int[2](1, 2.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c45.ml
  File "c45.ml", line 1, characters 47-50:
  1 | let _ = [%shader.fragment {| void { int w[2] = int[2](1, 2.0); } |}];;
                                                     ^^^
  Error: shader: array element type mismatch: expected int, got float
  [2]

Index assignment requires an array local.

  $ cat > c46.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float x = 1.0; x[0] = 2.0; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c46.ml
  File "c46.ml", line 1, characters 51-52:
  1 | let _ = [%shader.fragment {| void { float x = 1.0; x[0] = 2.0; } |}];;
                                                         ^
  Error: shader: "x" is not an array
  [2]

Indexing a stage declaration is rejected (arrays are locals-only).

  $ cat > c47.ml <<'EOF'
  > let _ = [%shader.fragment {| uniform u : float; void { u[0] = 1.0; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c47.ml
  File "c47.ml", line 1, characters 55-56:
  1 | let _ = [%shader.fragment {| uniform u : float; void { u[0] = 1.0; } |}];;
                                                             ^
  Error: shader: "u" is not a local array variable
  [2]

Zero-sized arrays are rejected.

  $ cat > c48.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float w[0] = float[0](); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c48.ml
  File "c48.ml", line 1, characters 42-43:
  1 | let _ = [%shader.fragment {| void { float w[0] = float[0](); } |}];;
                                                ^
  Error: shader: array size must be positive
  [2]

++/-- on non-scalar array elements are rejected.

  $ cat > c49.ml <<'EOF'
  > let _ = [%shader.fragment {| void { vec3 p[2] = vec3[2](vec3(0.0), vec3(0.0)); p[0]++; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c49.ml
  File "c49.ml", line 1, characters 79-80:
  1 | let _ = [%shader.fragment {| void { vec3 p[2] = vec3[2](vec3(0.0), vec3(0.0)); p[0]++; } |}];;
                                                                                     ^
  Error: shader: ++/-- only valid on int or float array elements, got vec3
  [2]

Indexing a non-array expression is rejected.

  $ cat > c50.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float x = 1.0; float y = x[0]; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c50.ml
  File "c50.ml", line 1, characters 62-63:
  1 | let _ = [%shader.fragment {| void { float x = 1.0; float y = x[0]; } |}];;
                                                                    ^
  Error: shader: cannot index value of type float
  [2]

Element assignment type mismatches are rejected.

  $ cat > c51.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float w[2] = float[2](1.0, 2.0); w[0] = vec3(1.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c51.ml
  File "c51.ml", line 1, characters 69-70:
  1 | let _ = [%shader.fragment {| void { float w[2] = float[2](1.0, 2.0); w[0] = vec3(1.0); } |}];;
                                                                           ^
  Error: shader: assignment type mismatch for "w"[...]: expected float, got
         vec3
  [2]

Array types are not valid in stage interface declarations.

  $ cat > c52.ml <<'EOF'
  > let _ = [%shader.fragment {| uniform w : float[4]; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c52.ml
  File "c52.ml", line 1, characters 46-47:
  1 | let _ = [%shader.fragment {| uniform w : float[4]; void { } |}];;
                                                    ^
  Error: shader: expected ;
  [2]

Whole-array assignment is rejected; elements must be assigned
individually.

  $ cat > c53.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float w[2] = float[2](1.0, 2.0); float v[2] = float[2](3.0, 4.0); w = v; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c53.ml
  File "c53.ml", line 1, characters 102-103:
  1 | let _ = [%shader.fragment {| void { float w[2] = float[2](1.0, 2.0); float v[2] = float[2](3.0, 4.0); w = v; } |}];;
                                                                                                            ^
  Error: shader: whole-array assignment is not supported; use element
         assignment "w"[i] = ...
  [2]

Array locals cannot be copy-initialised from another array; the
initializer must be an array constructor.

  $ cat > c54.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float w[2] = float[2](1.0, 2.0); float v[2] = w; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c54.ml
  File "c54.ml", line 1, characters 75-76:
  1 | let _ = [%shader.fragment {| void { float w[2] = float[2](1.0, 2.0); float v[2] = w; } |}];;
                                                                                 ^
  Error: shader: array local "v" must be initialized with an array constructor
         T[N](...)
  [2]

GLSL keywords are reserved in declarations (previously these slipped
through to a runtime Invalid_argument from the façade).

  $ cat > c55.ml <<'EOF'
  > let _ = [%shader.fragment {| uniform discard : float; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c55.ml
  File "c55.ml", line 1, characters 37-44:
  1 | let _ = [%shader.fragment {| uniform discard : float; void { } |}];;
                                           ^^^^^^^
  Error: shader: "discard" is reserved
  [2]

WGSL-only keywords are reserved too.

  $ cat > c57.ml <<'EOF'
  > let _ = [%shader.fragment {| uniform fn : float; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c57.ml
  File "c57.ml", line 1, characters 37-39:
  1 | let _ = [%shader.fragment {| uniform fn : float; void { } |}];;
                                           ^^
  Error: shader: "fn" is reserved
  [2]

Generated-name prefixes are reserved in declarations.

  $ cat > c56.ml <<'EOF'
  > let _ = [%shader.vertex {| uniform _l1 : float; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c56.ml
  File "c56.ml", line 1, characters 35-38:
  1 | let _ = [%shader.vertex {| uniform _l1 : float; void { } |}];;
                                         ^^^
  Error: shader: "_l1" is reserved
  [2]

Locals reject every generated prefix, not just [_pN].

  $ cat > c58.ml <<'EOF'
  > let _ = [%shader.fragment {| void { float _f3 = 1.0; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c58.ml
  File "c58.ml", line 1, characters 42-45:
  1 | let _ = [%shader.fragment {| void { float _f3 = 1.0; } |}];;
                                                ^^^
  Error: shader: "_f3" is reserved
  [2]

The helper-emission prefix is reserved in declarations.

  $ cat > c59.ml <<'EOF'
  > let _ = [%shader.vertex {| uniform _fn_shade : float; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c59.ml
  File "c59.ml", line 1, characters 35-44:
  1 | let _ = [%shader.vertex {| uniform _fn_shade : float; void { } |}];;
                                         ^^^^^^^^^
  Error: shader: "_fn_shade" is reserved
  [2]

`frag_coord()` is only valid in fragment shaders.

  $ cat > c60.ml <<'EOF'
  > let _ = [%shader.vertex {| void { gl_Position = frag_coord(); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c60.ml
  File "c60.ml", line 1, characters 48-58:
  1 | let _ = [%shader.vertex {| void { gl_Position = frag_coord(); } |}];;
                                                      ^^^^^^^^^^
  Error: shader: frag_coord() is only valid in a fragment shader
  [2]

Derivatives are only valid in fragment shaders.

  $ cat > c61.ml <<'EOF'
  > let _ = [%shader.vertex {| void { float dx = dpdx(1.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c61.ml
  File "c61.ml", line 1, characters 45-49:
  1 | let _ = [%shader.vertex {| void { float dx = dpdx(1.0); } |}];;
                                                   ^^^^
  Error: shader: dpdx is only valid in a fragment shader
  [2]

Derivatives in helper bodies are also checked against the shader stage.

  $ cat > c62.ml <<'EOF'
  > let _ = [%shader.vertex {| float dx() { return dpdx(1.0); } void { gl_Position = vec4(dx()); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c62.ml
  File "c62.ml", line 1, characters 47-51:
  1 | let _ = [%shader.vertex {| float dx() { return dpdx(1.0); } void { gl_Position = vec4(dx()); } |}];;
                                                     ^^^^
  Error: shader: dpdx is only valid in a fragment shader
  [2]
