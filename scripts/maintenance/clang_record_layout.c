/* Author: Carter Schonwald. Ask the selected Clang target about declarations
   in ONE preprocessed translation unit. Keys are physical source offsets and
   field ordinals, not presumed filenames, type spellings, or dump order. */
#include <clang-c/Index.h>
#include <stdio.h>
#include <stdlib.h>

struct record { unsigned offset, ordinal; };

static enum CXVisitorResult field(CXCursor cursor, CXClientData data)
{
    struct record *r = data;
    CXType type = clang_getCursorType(cursor);
    CXType base = clang_getCanonicalType(type);
    long long child = -1;
    if (base.kind == CXType_Record) {
        CXCursor decl = clang_getCursorDefinition(clang_getTypeDeclaration(base));
        if (!clang_Cursor_isNull(decl)) {
            unsigned off;
            clang_getSpellingLocation(clang_getRangeStart(clang_getCursorExtent(decl)), NULL,NULL,NULL,&off);
            child = off;
        }
    }
    printf("F %u %u %lld %lld %lld %d %lld\n", r->offset, r->ordinal++,
           clang_Cursor_getOffsetOfField(cursor), clang_Type_getSizeOf(type),
           clang_Type_getAlignOf(type), clang_getFieldDeclBitWidth(cursor), child);
    return CXVisit_Continue;
}

static enum CXChildVisitResult visit(CXCursor cursor, CXCursor parent, CXClientData data)
{
    (void)parent;
    (void)data;
    enum CXCursorKind k = clang_getCursorKind(cursor);
    if ((k == CXCursor_StructDecl || k == CXCursor_UnionDecl) && clang_isCursorDefinition(cursor)) {
        CXSourceLocation start = clang_getRangeStart(clang_getCursorExtent(cursor));
        if (!clang_Location_isFromMainFile(start)) return CXChildVisit_Continue;
        struct record r = {0,0};
        clang_getSpellingLocation(start, NULL, NULL, NULL, &r.offset);
        CXType type = clang_getCursorType(cursor);
        printf("R %u %lld %lld\n", r.offset, clang_Type_getSizeOf(type), clang_Type_getAlignOf(type));
        clang_Type_visitFields(type, field, &r);
    }
    return CXChildVisit_Recurse;
}

int main(int argc, char **argv)
{
    if (argc != 3) { fputs("usage: clang-record-layout TARGET INPUT.i\n", stderr); return 2; }
    CXIndex index = clang_createIndex(0,1);
    const char *args[] = {"-target",argv[1],"-x","cpp-output","-std=gnu17","-nostdinc"};
    CXTranslationUnit unit = NULL;
    int status = 1;
    if (clang_parseTranslationUnit2(index,argv[2],args,6,NULL,0,0,&unit) != CXError_Success)
        goto done;
    for (unsigned i=0; i<clang_getNumDiagnostics(unit); ++i) {
        CXDiagnostic d = clang_getDiagnostic(unit,i);
        enum CXDiagnosticSeverity severity = clang_getDiagnosticSeverity(d);
        clang_disposeDiagnostic(d);
        if (severity >= CXDiagnostic_Error) goto done;
    }
    CXTargetInfo target = clang_getTranslationUnitTargetInfo(unit);
    if (!target) goto done;
    CXString triple = clang_TargetInfo_getTriple(target);
    printf("T %s\n",clang_getCString(triple));
    clang_disposeString(triple);
    clang_TargetInfo_dispose(target);
    clang_visitChildren(clang_getTranslationUnitCursor(unit),visit,NULL);
    status = ferror(stdout) ? 1 : 0;
done:
    if (unit) clang_disposeTranslationUnit(unit);
    clang_disposeIndex(index);
    return status;
}
