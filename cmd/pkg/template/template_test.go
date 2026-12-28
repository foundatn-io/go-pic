package template

import (
	"bytes"
	"go/format"
	"reflect"
	"strings"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/foundatn-io/go-pic/pkg/lex"
)

func TestTranslateToGoType(t *testing.T) {
	t.Parallel()
	for _, tt := range []struct {
		name string
		rec  *lex.Record
		want string
	}{
		{"string", &lex.Record{Typ: reflect.String}, "string"},
		{"int", &lex.Record{Typ: reflect.Int}, "int"},
		{"uint", &lex.Record{Typ: reflect.Uint}, "uint"},
		{"float64", &lex.Record{Typ: reflect.Float64}, "float64"},
		{"struct uses sanitized name", &lex.Record{Typ: reflect.Struct, Name: "MY-GROUP"}, "MYGROUP"},
		{"slice prefix when occurs", &lex.Record{Typ: reflect.String, Occurs: 3}, "[]string"},
	} {
		tt := tt
		t.Run(tt.name, func(t *testing.T) {
			t.Parallel()
			require.Equal(t, tt.want, translateToGoType(tt.rec))
		})
	}
}

func TestTranslateToGoType_PanicsOnUnknown(t *testing.T) {
	t.Parallel()
	require.Panics(t, func() {
		translateToGoType(&lex.Record{Typ: reflect.Complex128})
	})
}

func TestSanitiseName(t *testing.T) {
	t.Parallel()
	require.Equal(t, "DUMMYGROUP1", sanitiseName("DUMMY-GROUP-1"))
	require.Equal(t, "ABC", sanitiseName("A.B.C"))
	require.Equal(t, "plain", sanitiseName("plain"))
}

func TestCheckIfStruct(t *testing.T) {
	t.Parallel()
	require.True(t, checkIfStruct(&lex.Record{Typ: reflect.Struct}))
	require.False(t, checkIfStruct(&lex.Record{Typ: reflect.String}))
}

func TestGeneratePicTag(t *testing.T) {
	t.Parallel()
	ts := newTemplateState()
	// Consecutive fields advance the running start/end cursor.
	require.Equal(t, "`pic:\"1,5\"`", ts.generatePicTag(5, 0))
	require.Equal(t, "`pic:\"6,7\"`", ts.generatePicTag(2, 0))

	// An occurs count multiplies the element size and adds a 3rd tag element.
	occ := newTemplateState()
	require.Equal(t, "`pic:\"1,15,3\"`", occ.generatePicTag(5, 3))
}

func TestGenerateIndexComment(t *testing.T) {
	t.Parallel()
	require.Equal(t, " // start:1 end:5", newTemplateState().generateIndexComment(5, 0))
	require.Equal(t, " // start:1 end:6", newTemplateState().generateIndexComment(3, 2))
}

func TestCalculateElementSize(t *testing.T) {
	t.Parallel()
	ts := newTemplateState()
	require.Equal(t, 5, ts.calculateElementSize(5, 0))
	require.Equal(t, 15, ts.calculateElementSize(5, 3))
}

// TestCopybookTemplate_Execute renders a small record tree end-to-end, covering
// the struct/group template builders and the constructStruct/retrieveStructs
// helpers that the per-function tests cannot reach directly.
func TestCopybookTemplate_Execute(t *testing.T) {
	t.Parallel()
	root := &lex.Record{
		Name: "root",
		Typ:  reflect.Struct,
		Children: []*lex.Record{
			{Name: "FIELD-A", Typ: reflect.Uint, Length: 5},
			{
				Name: "GRP",
				Typ:  reflect.Struct,
				Children: []*lex.Record{
					{Name: "FIELD-B", Typ: reflect.String, Length: 3},
				},
			},
		},
	}
	data := struct {
		Package string
		Root    *lex.Record
	}{Package: "demo", Root: root}

	var b bytes.Buffer
	require.NoError(t, Copybook().Execute(&b, data))

	out := b.String()
	require.Contains(t, out, "package demo")
	require.Contains(t, out, "type root struct")
	require.Contains(t, out, "FIELDA uint")
	require.Contains(t, out, "type GRP struct")
	require.Contains(t, out, "FIELDB string")
}

func TestCopybookTemplate_GroupOffsets(t *testing.T) {
	t.Parallel()
	root := &lex.Record{
		Name: "root",
		Typ:  reflect.Struct,
		Children: []*lex.Record{
			{Name: "HEADER", Typ: reflect.String, Length: 2},
			{Name: "OUTER", Typ: reflect.Struct, Length: 7, Children: []*lex.Record{
				{Name: "FLAG", Typ: reflect.Uint, Length: 1},
				{Name: "INNER", Typ: reflect.Struct, Length: 6, Children: []*lex.Record{
					{Name: "ITEM", Typ: reflect.String, Length: 2, Occurs: 3},
				}},
			}},
			{Name: "NEXT", Typ: reflect.Struct, Length: 4, Children: []*lex.Record{
				{Name: "TAIL", Typ: reflect.String, Length: 4},
			}},
		},
	}
	var b bytes.Buffer
	require.NoError(t, Copybook().Execute(&b, struct {
		Package string
		Root    *lex.Record
	}{"demo", root}))
	src, err := format.Source(b.Bytes())
	require.NoError(t, err)

	// Tags are relative to each struct, but comments refer to the whole copybook.
	lines := strings.Split(string(src), "\n")
	for i, line := range lines {
		lines[i] = strings.Join(strings.Fields(line), " ")
	}
	require.Contains(t, lines, "HEADER string `pic:\"1,2\"` // start:1 end:2")
	require.Contains(t, lines, "OUTER OUTER `pic:\"3,9\"` // start:3 end:9")
	require.Contains(t, lines, "FLAG uint `pic:\"1,1\"` // start:3 end:3")
	require.Contains(t, lines, "INNER INNER `pic:\"2,7\"` // start:4 end:9")
	require.Contains(t, lines, "ITEM []string `pic:\"1,6,3\"` // start:4 end:9")
	require.Contains(t, lines, "NEXT NEXT `pic:\"10,13\"` // start:10 end:13")
	require.Contains(t, lines, "TAIL string `pic:\"1,4\"` // start:10 end:13")
}

func TestCopybookTemplate_GroupWithoutFields(t *testing.T) {
	t.Parallel()
	ts := newTemplateState()
	require.Empty(t, ts.constructStruct(&lex.Record{Name: "EMPTY", Typ: reflect.Struct}))
	require.Equal(t, " // start:1 end:2", ts.generateIndexComment(2, 0))
}
