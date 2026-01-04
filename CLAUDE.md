# GDL/Gendl Development Guidelines for Claude

## cl-who LHTML Format

When working with GDL web applications (GWL - Generative Web Language), use **cl-who native format** for HTML generation.

### Native Format (Preferred)
```lisp
(:tag-name :attr1 value1 :attr2 value2 "content" more-content)
```

### Old htmlgen Format (Avoid)
```lisp
((:tag-name :attr1 value1 :attr2 value2) "content" more-content)
```

### Examples

**Link tags:**
```lisp
;; GOOD - cl-who native
(:a :href "/path" :class "style" "Link Text")

;; BAD - htmlgen compat (extra parens)
((:a :href "/path" :class "style") "Link Text")
```

**Div tags:**
```lisp
;; GOOD
(:div :class "container"
  (:p "Paragraph text")
  (:p "More text"))

;; BAD
((:div :class "container")
  ((:p) "Paragraph text")
  ((:p) "More text"))
```

## GDL Structural Editing

Always reference `/mnt/project/gendl-editing-SKILL.md` for detailed guidance on editing `define-object` forms.

### Key Principle: Sections Are Lists
Each section keyword (`:input-slots`, `:computed-slots`, `:objects`, `:hidden-objects`) is followed by ONE list containing multiple specifications:

```lisp
:hidden-objects
((spec1 ...) (spec2 ...) (spec3 ...))
```

NOT:
```lisp
:hidden-objects
(spec1 ...)    ;; WRONG
(spec2 ...)    ;; These are outside the section!
```

### Safe Editing Workflow
1. Enable paredit: `(paredit-mode 1)`
2. Find section: `(search-forward ":hidden-objects")`
3. Enter outer list: `(down-list)`
4. Navigate past specs: `(forward-sexp)` repeatedly
5. Insert new spec as sibling
6. Verify balance: `(check-parens)`
7. Save: `(save-buffer)`

## Common Pitfalls

1. **Don't use wholesale file replacement** for complex define-object forms
2. **Always check-parens** before saving
3. **Use incremental edits** with search/kill-sexp/insert pattern
4. **When stuck**: Ask Dave to create placeholder comment for balanced insertion

