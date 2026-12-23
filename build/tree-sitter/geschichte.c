// What `geschichte.code.tree-sitter` calls. It copies a whole syntax tree at
// once: a call for each node would take longer than parsing.
#include <stdlib.h>
#include <tree_sitter/api.h>

#define EXPORT(name) __attribute__((export_name(name)))

const TSLanguage *tree_sitter_python(void);

// The order is that of `languages` in the namespace.
static const TSLanguage *language(int index) {
  switch (index) {
    case 0: return tree_sitter_python();
    default: return NULL;
  }
}

EXPORT("allocate") void *allocate(int size) { return malloc(size); }
EXPORT("release") void release(void *pointer) { free(pointer); }

EXPORT("symbol_name") const char *symbol_name(int index, int symbol) {
  return ts_language_symbol_name(language(index), symbol);
}
EXPORT("symbol_count") int symbol_count(int index) {
  return ts_language_symbol_count(language(index));
}
EXPORT("field_name") const char *field_name(int index, int field) {
  return ts_language_field_name_for_id(language(index), field);
}
EXPORT("field_count") int field_count(int index) {
  return ts_language_field_count(language(index));
}

// The named nodes in the order of the text, for `release`: how many there are,
// whether there are syntax errors, and for each its symbol, field (0 for none),
// start, end (both in bytes) and depth. NULL without memory.
EXPORT("parse") int *parse(int index, const char *utf16, int bytes) {
  TSParser *parser = ts_parser_new();
  ts_parser_set_language(parser, language(index));
  TSTree *tree = ts_parser_parse_string_encoding(parser, NULL, utf16, bytes, TSInputEncodingUTF16LE);
  TSNode root = ts_tree_root_node(tree);
  TSTreeCursor cursor = ts_tree_cursor_new(root);
  int capacity = 1024, count = 0, depth = 0;
  int *result = malloc((2 + capacity * 5) * sizeof(int));
  while (result) {
    TSNode node = ts_tree_cursor_current_node(&cursor);
    if (ts_node_is_named(node)) {
      if (count == capacity) {
        capacity *= 2;
        int *larger = realloc(result, (2 + capacity * 5) * sizeof(int));
        if (!larger) free(result);
        result = larger;
        if (!result) break;
      }
      int *out = result + 2 + count++ * 5;
      out[0] = ts_node_symbol(node);
      out[1] = ts_tree_cursor_current_field_id(&cursor);
      out[2] = ts_node_start_byte(node);
      out[3] = ts_node_end_byte(node);
      out[4] = depth;
    }
    if (ts_tree_cursor_goto_first_child(&cursor)) { depth++; continue; }
    int more;
    while (!(more = ts_tree_cursor_goto_next_sibling(&cursor)) && ts_tree_cursor_goto_parent(&cursor)) depth--;
    if (!more) break;
  }
  if (result) {
    result[0] = count;
    result[1] = ts_node_has_error(root);
  }
  ts_tree_cursor_delete(&cursor);
  ts_tree_delete(tree);
  ts_parser_delete(parser);
  return result;
}
