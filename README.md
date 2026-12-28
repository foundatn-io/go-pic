# 📺  go-pic
COBOL PIC (Picture) clause parsing library

[![Go Report Card](https://goreportcard.com/badge/github.com/foundatn-io/go-pic)](https://goreportcard.com/report/github.com/foundatn-io/go-pic)
[![GoDoc](https://pkg.go.dev/badge/github.com/foundatn-io/go-pic?status.svg)](https://pkg.go.dev/github.com/foundatn-io/go-pic?tab=doc)
[![Sourcegraph](https://sourcegraph.com/github.com/foundatn-io/go-pic/-/badge.svg)](https://sourcegraph.com/github.com/foundatn-io/go-pic?badge)
[![Release](https://img.shields.io/github/release/foundatn-io/go-pic.svg?style=flat-square)](https://github.com/foundatn-io/go-pic/releases)
[![License](https://img.shields.io/badge/License-MIT-blue.svg)](https://github.com/foundatn-io/go-pic/blob/master/LICENSE)
[![codebeat badge](https://codebeat.co/badges/0e7b507d-633f-4d0c-b7d3-307e21f6b8eb)](https://codebeat.co/projects/github-com-pgmitche-go-pic-master)

## 🤷🏽‍ What is go-pic

`gopic` is both a tool and package, it's purpose is to help you process COBOL copybook files with ease

#### 📤 Unmarshaller

`gopic` can be used to enable simpler 1:1 mapping of PIC definitions to Go structs. 

Simply open your data file and pass it to a gopic decoder with the struct that represents the source
copybook

<details><summary><b>Show usage</b></summary>

1. Import gopic

    ```go
    import (
        pic "github.com/foundatn-io/go-pic"
    )
    ```

2. Tag your structs

    Say your copybook data looks like
    ```
    000180      15  PropertyA    PIC X(5).     00000117
    000190      15  PropertyB    PIC X(2).     00000118
    ```
    You would tag your struct like so, where the tag is the 1-based, inclusive
    byte range `start,end` that the field occupies on each line
    ```go
    type yourStruct struct {
        PropertyA string `pic:"1,5"`  // bytes 1-5
        PropertyB string `pic:"6,7"`  // bytes 6-7
    }
    ```
    Use `pic:"-"` to skip a field, and a third element `pic:"start,end,occurs"`
    for a repeated (OCCURS) field that decodes into a slice.

3. Prepare a decoder and unmarshal your input

    ```go
    d := pic.NewDecoder(f) // where f is your io.Reader / data
    typ := yourStruct{} // with pic tags
    if err := d.Decode(typ); err != nil {
            log.Fatal(err)
    }
    ```

</details>

#### 📥 Struct generator

`gopic` can be used to generate simpler 1:1 mapping of PIC definitions to Go structs. 

`gopic` provides support to generate flattened Go struct representations of your COBOL copybooks, tagged with length statements and assigned the appropriate type for unmarshalling files that match your COBOL copybook definitions, so you need not manually create or tag your structs when using `go-pic` for unmarshalling.

<details><summary><b>Show usage</b></summary>

1. Install gopic!

    Get started using `gopic` by for struct generation by running:

    ```shell script
    git clone github.com/foundatn-io/go-pic
    cd go-pic
    make install
    ```
   
2. Generate structs from a copybook file (long-form flags)
    
    ```shell script
    gopic file --package=shipping --output=shipping --input=cobolstuff/copybook-shipping.txt
    ```
    
3. Generate many structs from a directory containing only copybooks (short-form flags)

    ```shell script
    gopic dir -p mystructsdir -o mystructsdir -i cobolstuff
    ```

</details>

Generated `pic` tags use offsets relative to the containing struct. The `start` and `end` comments show one-based, inclusive byte positions in the entire copybook. A group spans its children's bytes, so nesting groups does not shift the positions of later fields.

For example, the example copybook clauses:

```
000180      15  PropertyA    PIC 9(5).     00000117
000190      15  PropertyB    PIC X(2).     00000118
```

if generated with `gopic` becomes:

```go
type Copybook struct {
    PropertyA uint   `pic:"1,5"`  // start:1 end:5
    PropertyB string `pic:"6,7"`  // start:6 end:7
}
```

### PIC symbol support

`gopic` sizes and types the common PIC symbols:

| Symbol | Meaning              | Bytes                                   | Go type   |
|--------|----------------------|-----------------------------------------|-----------|
| `9`    | digit                | 1 each                                  | `uint`    |
| `X`    | any character        | 1 each                                  | `string`  |
| `A`    | alphabetic           | 1 each                                  | `string`  |
| `S`    | operational sign     | 0 (overpunch); 1 with `--sign-separate` | `int`     |
| `V`    | implied decimal point| 0 (positional)                          | `float64` |
| `P`    | assumed decimal scale| 0 (positional)                          | `float64` |

By default a signed field (`S9(4)`) follows the COBOL `USAGE DISPLAY` default and
overpunches its sign onto a digit, so it occupies no extra byte.

A `SIGN IS [LEADING|TRAILING] SEPARATE [CHARACTER]` clause written explicitly on a
field is parsed and honored for that field — the field reserves one byte for the
sign. For copybooks where separateness comes from a compiler option rather than
the text, pass `--sign-separate` (or `lex.WithSignSeparate()` in the library) to
treat all signed fields as separate; an explicit per-field clause always wins.

### 🚧 Alas, these are not yet supported
 - Numeric-edited PIC clauses (`Z`, `$`, `+`, `CR`, `B`, `0`, `/`, …)
 - `SIGN` declared on a group/record level (only field-level SIGN clauses are read)
 - Level indicator 88 enums are skipped
 - Level indicator 77 items which cannot be sub-divided