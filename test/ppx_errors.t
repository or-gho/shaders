PPX compile-time error snapshots.

Each case feeds an invalid [%shader.*| ... |}] payload through
./ppx_cli.exe (the shaders_ppx rewriter) and snapshots the located
compiler error.  All cases must exit non-zero with a "shader:" message.

Assigning to an attribute is rejected (attributes are inputs).

  $ cat > c1.ml <<'EOF'
  > let _ = [%shader.vertex {| attribute a : vec3; void { a = vec3(0.0,0.0,0.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c1.ml
  File "c1.ml", line 1, characters 56-57:
  1 | let _ = [%shader.vertex {| attribute a : vec3; void { a = vec3(0.0,0.0,0.0); } |}];;
                                                              ^
  Error: shader: cannot assign to attribute "a"
  [2]

Assigning to a fragment-stage varying is rejected.

  $ cat > c2.ml <<'EOF'
  > let _ = [%shader.fragment {| varying v : vec3; output o : vec4; void { v = vec3(0.0,0.0,0.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c2.ml
  File "c2.ml", line 1, characters 73-74:
  1 | let _ = [%shader.fragment {| varying v : vec3; output o : vec4; void { v = vec3(0.0,0.0,0.0); } |}];;
                                                                               ^
  Error: shader: cannot assign to fragment varying "v"
  [2]

Unbound identifiers in expressions are rejected.

  $ cat > c3.ml <<'EOF'
  > let _ = [%shader.vertex {| attribute position : vec3; void { gl_Position = vec4(position, bogus); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c3.ml
  File "c3.ml", line 1, characters 92-97:
  1 | let _ = [%shader.vertex {| attribute position : vec3; void { gl_Position = vec4(position, bogus); } |}];;
                                                                                                  ^^^^^
  Error: shader: unbound identifier "bogus"
  [2]

Binary operators on mismatched types are rejected.

  $ cat > c4.ml <<'EOF'
  > let _ = [%shader.vertex {| attribute position : vec3; uniform t : float; void { gl_Position = vec4(position + t, 1.0); } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c4.ml
  File "c4.ml", line 1, characters 110-111:
  1 | let _ = [%shader.vertex {| attribute position : vec3; uniform t : float; void { gl_Position = vec4(position + t, 1.0); } |}];;
                                                                                                                    ^
  Error: shader: unsupported operator + on these types
  [2]

'attribute' declarations are only valid in vertex shaders.

  $ cat > c5.ml <<'EOF'
  > let _ = [%shader.fragment {| attribute a : vec3; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c5.ml
  File "c5.ml", line 1, characters 41-42:
  1 | let _ = [%shader.fragment {| attribute a : vec3; void { } |}];;
                                               ^
  Error: shader: 'attribute' is only valid in a vertex shader
  [2]

'output' declarations are only valid in fragment shaders.

  $ cat > c6.ml <<'EOF'
  > let _ = [%shader.vertex {| output o : vec4; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c6.ml
  File "c6.ml", line 1, characters 36-37:
  1 | let _ = [%shader.vertex {| output o : vec4; void { } |}];;
                                          ^
  Error: shader: 'output' is only valid in a fragment shader
  [2]

Unknown type names are rejected.

  $ cat > c7.ml <<'EOF'
  > let _ = [%shader.vertex {| uniform x : bogus; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c7.ml
  File "c7.ml", line 1, characters 41-46:
  1 | let _ = [%shader.vertex {| uniform x : bogus; void { } |}];;
                                               ^^^^^
  Error: shader: unknown type "bogus"
  [2]

The gl_ prefix is reserved for built-ins.

  $ cat > c8.ml <<'EOF'
  > let _ = [%shader.vertex {| uniform gl_Foo : float; void { } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c8.ml
  File "c8.ml", line 1, characters 37-43:
  1 | let _ = [%shader.vertex {| uniform gl_Foo : float; void { } |}];;
                                           ^^^^^^
  Error: shader: "gl_Foo" is reserved
  [2]

Assignment to an undeclared variable is rejected.

  $ cat > c9.ml <<'EOF'
  > let _ = [%shader.vertex {| uniform u : float; void { zzz = 1.0; } |}];;
  > EOF
  $ ocamlc -c -ppx ./ppx_cli.exe c9.ml
  File "c9.ml", line 1, characters 55-58:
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
  File "c10.ml", line 1, characters 56-57:
  1 | let _ = [%shader.fragment {| varying v : vec3; void { v = vec3(0.0); } |}];;
                                                              ^
  Error: shader: cannot assign to fragment varying "v"
  [2]
