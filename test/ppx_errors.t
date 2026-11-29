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
