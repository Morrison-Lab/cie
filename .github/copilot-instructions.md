# GitHub Copilot Instructions

Follow [`AGENTS.md`](../AGENTS.md), which describes this repository and links the lab's rules for lecture notes.
This file adds the citation rules.

## Citation Requirements

**Always cite sources explicitly** when adding content to the book:

- Use proper academic citations (e.g., `@author2024title`) for all information drawn from external sources
- Add citation references to `references/references.bib` with complete bibliographic information
- Cite web resources using `@misc` entries with title, author, year, URL, and note fields
- Include citations inline at the point where information is used, not just at the end of sections
- When summarizing content from websites, cite the specific page, not just the general domain
- In a definition, theorem, or named method, cite the Wikipedia article too, beside the primary source,
  as psw requires in [Cite Wikipedia, beside the primary source](https://morrison-lab.github.io/psw/chapters/citations-evidence.html#cite-wikipedia-beside-the-primary-source).
  Do not ask for such a citation to be removed.

### Examples

**Good:**
```markdown
A **collider** is a variable that is caused by two or more other variables 
in a causal diagram [@catalogofbias_collider].
```

**Bad:**
```markdown
A **collider** is a variable that is caused by two or more other variables 
in a causal diagram.
(Missing citation even though content is from catalogofbias.org)
```

### Citation Placement

- Definitions: Cite immediately after the definition
- Examples: Cite the original source AND any secondary source discussing it
- Concepts: Cite at first introduction
- Methods: Cite where the method is described

## General Guidelines

- Maintain consistency with existing book style and formatting
- Use Quarto markdown syntax
- Include proper cross-references within the book
- Test that citations render correctly in the bibliography
