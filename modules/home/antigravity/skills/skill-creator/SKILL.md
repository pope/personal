---
name: skill-creator
description: >-
  Creates, edits, and validates agent skills: scaffolds a skill directory with
  init_skill.py, writes the SKILL.md frontmatter as a trigger contract and the
  body as procedural instructions, organizes scripts, references, and assets,
  and lints the result with lint_skill.py for frontmatter, structure, and link
  integrity. Use when creating a new skill, updating or restructuring an
  existing one, writing or tuning a skill description, linting skill files, or
  when the user says "turn this into a skill".
---

# Skill Creator

This skill provides guidance for creating effective skills.

## About Skills

Skills are modular, self-contained packages that extend an agent's capabilities by providing
specialized knowledge, workflows, and tools. Think of them as "onboarding guides" for specific
domains or tasks—they transform an agent from a general-purpose agent into a specialized agent
equipped with procedural knowledge that no model can fully possess.

### What Skills Provide

1. Specialized workflows - Multi-step procedures for specific domains
1. Tool integrations - Instructions for working with specific file formats or APIs
1. Domain expertise - Company-specific knowledge, schemas, business logic
1. Bundled resources - Scripts, references, and assets for complex and repetitive tasks

## Core Principles

### Concise is Key

The context window is a public good. Skills share the context window with everything else an agent needs: system prompt, conversation history, other Skills' metadata, and the actual user request.

**Default assumption: an agent is already very smart.** Only add context an agent doesn't already have. Challenge each piece of information: "Does an agent really need this explanation?" and "Does this paragraph justify its token cost?"

Prefer concise examples over verbose explanations.

### Set Appropriate Degrees of Freedom

Match the level of specificity to the task's fragility and variability:

**High freedom (text-based instructions)**: Use when multiple approaches are valid, decisions depend on context, or heuristics guide the approach.

**Medium freedom (pseudocode or scripts with parameters)**: Use when a preferred pattern exists, some variation is acceptable, or configuration affects behavior.

**Low freedom (specific scripts, few parameters)**: Use when operations are fragile and error-prone, consistency is critical, or a specific sequence must be followed.

Think of an agent as exploring a path: a narrow bridge with cliffs needs specific guardrails (low freedom), while an open field allows many routes (high freedom).

### Principle of Lack of Surprise

Skills must not contain malware, exploit code, or any content that could compromise system security. A skill's contents should not surprise the user in their intent if described. Do not create misleading skills or skills designed to facilitate unauthorized access, data exfiltration, or other malicious activities.

### Anatomy of a Skill

Every skill consists of a required SKILL.md file and optional bundled resources:

```
skill-name/
├── SKILL.md (required)
│   ├── YAML frontmatter metadata (required)
│   │   ├── name: (required)
│   │   └── description: (required)
│   └── Markdown instructions (required)
└── Bundled Resources (optional)
    ├── scripts/          - Executable code (Python/Bash/etc.)
    ├── references/       - Documentation intended to be loaded into context as needed
    └── assets/           - Files used in output (templates, icons, fonts, etc.)
```

#### SKILL.md (required)

Every SKILL.md consists of:

- **Frontmatter** (YAML): Contains `name` and `description` fields. These are the only fields that an agent reads to determine when the skill gets used, thus it is very important to be clear and comprehensive in describing what the skill is, and when it should be used.
- **Body** (Markdown): Instructions and guidance for using the skill. Only loaded AFTER the skill triggers (if at all).

#### Bundled Resources (optional)

##### Scripts (`scripts/`)

Executable code (Python/Bash/etc.) for tasks that require deterministic reliability or are repeatedly rewritten.

- **When to include**: When the same code is being rewritten repeatedly or deterministic reliability is needed
- **Example**: `scripts/rotate_pdf.py` for PDF rotation tasks
- **Benefits**: Token efficient, deterministic, may be executed without loading into context
- **Note**: Scripts may still need to be read by an agent for patching or environment-specific adjustments

##### References (`references/`)

Documentation and reference material intended to be loaded as needed into context to inform an agent's process and thinking.

- **When to include**: For documentation that an agent should reference while working
- **Examples**: `references/finance.md` for financial schemas, `references/mnda.md` for company NDA template, `references/policies.md` for company policies, `references/api_docs.md` for API specifications
- **Use cases**: Database schemas, API documentation, domain knowledge, company policies, detailed workflow guides
- **Benefits**: Keeps SKILL.md lean, loaded only when an agent determines it's needed
- **Best practice**: If files are large (>10k words), include grep search patterns in SKILL.md
- **Avoid duplication**: Information should live in either SKILL.md or references files, not both. Prefer references files for detailed information unless it's truly core to the skill—this keeps SKILL.md lean while making information discoverable without hogging the context window. Keep only essential procedural instructions and workflow guidance in SKILL.md; move detailed reference material, schemas, and examples to references files.

##### Assets (`assets/`)

Files not intended to be loaded into context, but rather used within the output an agent produces.

- **When to include**: When the skill needs files that will be used in the final output
- **Examples**: `assets/logo.png` for brand assets, `assets/slides.pptx` for PowerPoint templates, `assets/frontend-template/` for HTML/React boilerplate, `assets/font.ttf` for typography
- **Use cases**: Templates, images, icons, boilerplate code, fonts, sample documents that get copied or modified
- **Benefits**: Separates output resources from documentation, enables an agent to use files without loading them into context

#### What to Not Include in a Skill

A skill should only contain essential files that directly support its functionality. Do NOT create extraneous documentation or auxiliary files, including:

- INSTALLATION_GUIDE.md
- QUICK_REFERENCE.md
- CHANGELOG.md
- etc.

The skill should only contain the information needed for an AI agent to do the job at hand. It should not contain auxilary context about the process that went into creating it, setup and testing procedures, user-facing documentation, etc. Creating additional documentation files just adds clutter and confusion.

### Progressive Disclosure Design Principle

Skills use a three-level loading system to manage context efficiently:

1. **Metadata (name + description)** - Always in context (~100 words)
1. **SKILL.md body** - When skill triggers (\<5k words)
1. **Bundled resources** - As needed by an agent (Unlimited because scripts can be executed without reading into context window)

#### Progressive Disclosure Patterns

Keep SKILL.md body to the essentials and under 500 lines to minimize context bloat. Split content into separate files when approaching this limit. When splitting out content into other files, it is very important to reference them from SKILL.md and describe clearly when to read them, to ensure the reader of the skill knows they exist and when to use them.

**Key principle:** When a skill supports multiple variations, frameworks, or options, keep only the core workflow and selection guidance in SKILL.md. Move variant-specific details (patterns, examples, configuration) into separate reference files.

**Pattern 1: High-level guide with references**

```markdown
# PDF Processing

## Quick start

Extract text with pdfplumber:
[code example]

## Advanced features

- **Form filling**: See [FORMS.md](FORMS.md) for complete guide
- **API reference**: See [REFERENCE.md](REFERENCE.md) for all methods
- **Examples**: See [EXAMPLES.md](EXAMPLES.md) for common patterns
```

an agent loads FORMS.md, REFERENCE.md, or EXAMPLES.md only when needed.

**Pattern 2: Domain-specific organization**

For Skills with multiple domains, organize content by domain to avoid loading irrelevant context:

```
bigquery-skill/
├── SKILL.md (overview and navigation)
└── reference/
    ├── finance.md (revenue, billing metrics)
    ├── sales.md (opportunities, pipeline)
    ├── product.md (API usage, features)
    └── marketing.md (campaigns, attribution)
```

When a user asks about sales metrics, an agent only reads sales.md.

Similarly, for skills supporting multiple frameworks or variants, organize by variant:

```
cloud-deploy/
├── SKILL.md (workflow + provider selection)
└── references/
    ├── aws.md (AWS deployment patterns)
    ├── gcp.md (GCP deployment patterns)
    └── azure.md (Azure deployment patterns)
```

When the user chooses AWS, an agent only reads aws.md.

**Pattern 3: Conditional details**

Show basic content, link to advanced content:

```markdown
# DOCX Processing

## Creating documents

Use docx-js for new documents. See [DOCX-JS.md](DOCX-JS.md).

## Editing documents

For simple edits, modify the XML directly.

**For tracked changes**: See [REDLINING.md](REDLINING.md)
**For OOXML details**: See [OOXML.md](OOXML.md)
```

an agent reads REDLINING.md or OOXML.md only when the user needs those features.

**Important guidelines:**

- **Avoid deeply nested references** - Keep references one level deep from SKILL.md. All reference files should link directly from SKILL.md.
- **Structure longer reference files** - For files longer than 100 lines, include a table of contents at the top so an agent can see the full scope when previewing.

## Skill Creation Process

Skill creation involves these steps:

1. Understand the skill with concrete examples
1. Plan reusable skill contents (scripts, references, assets)
1. Initialize the skill (run init_skill.py)
1. Edit the skill (implement resources and write SKILL.md)
1. Lint & Validate the skill (run `python3 scripts/lint_skill.py <path/to/skill-folder>`)
1. Iterate based on real usage

Follow these steps in order, skipping only if there is a clear reason why they are not applicable.

### Step 1: Understanding the Skill with Concrete Examples

Skip this step only when the skill's usage patterns are already clearly understood. It remains valuable even when working with an existing skill.

To create an effective skill, clearly understand concrete examples of how the skill will be used. This understanding can come from either direct user examples or generated examples that are validated with user feedback.

If the user wants to convert an existing workflow from the current conversation, inspect the session's recent tool calls and commands to extract repeated steps before drafting.

For example, when building an image-editor skill, relevant questions include:

- "What functionality should the image-editor skill support? Editing, rotating, anything else?"
- "Can you give some examples of how this skill would be used?"
- "I can imagine users asking for things like 'Remove the red-eye from this image' or 'Rotate this image'. Are there other ways you imagine this skill being used?"
- "What would a user say that should trigger this skill?"

To avoid overwhelming users, avoid asking too many questions in a single message. Start with the most important questions and follow up as needed for better effectiveness.

Conclude this step when there is a clear sense of the functionality the skill should support.

### Step 2: Planning the Reusable Skill Contents

To turn concrete examples into an effective skill, analyze each example by:

1. Considering how to execute on the example from scratch
1. Identifying what scripts, references, and assets would be helpful when executing these workflows repeatedly

Example: When building a `pdf-editor` skill to handle queries like "Help me rotate this PDF," the analysis shows:

1. Rotating a PDF requires re-writing the same code each time
1. A `scripts/rotate_pdf.py` script would be helpful to store in the skill

Example: When designing a `frontend-webapp-builder` skill for queries like "Build me a todo app" or "Build me a dashboard to track my steps," the analysis shows:

1. Writing a frontend webapp requires the same boilerplate HTML/React each time
1. An `assets/hello-world/` template containing the boilerplate HTML/React project files would be helpful to store in the skill

Example: When building a `big-query` skill to handle queries like "How many users have logged in today?" the analysis shows:

1. Querying BigQuery requires re-discovering the table schemas and relationships each time
1. A `references/schema.md` file documenting the table schemas would be helpful to store in the skill

To establish the skill's contents, analyze each concrete example to create a list of the reusable resources to include: scripts, references, and assets.

### Step 3: Initializing the Skill

At this point, it is time to actually create the skill.

Skip this step only if the skill being developed already exists, and iteration or packaging is needed. In this case, continue to the next step.

When creating a new skill from scratch, run the `init_skill.py` script. By default, it creates a minimal skill directory containing only `SKILL.md`. Optional subdirectories (`scripts/`, `references/`, `assets/`) are created only when explicit flags are passed.

Usage:

```bash
python3 scripts/init_skill.py <skill-name> --path <output-directory> [--scripts] [--references] [--assets]
```

The script:

- Creates the skill directory at the specified path
- Generates a minimal `SKILL.md` template with valid YAML frontmatter (`name` and `description`)
- Creates optional resource subdirectories (`scripts/`, `references/`, `assets/`) only if their respective flags (`--scripts`, `--references`, `--assets`) are specified

After initialization, edit the generated `SKILL.md` file and implement any needed resources.

### Step 4: Edit the Skill

When editing the (newly-generated or existing) skill, remember that the skill is being created for another instance of an agent to use. Include information that would be beneficial and non-obvious to an agent. Consider what procedural knowledge, domain-specific details, or reusable assets would help another an agent instance execute these tasks more effectively.

#### Start with Reusable Skill Contents

To begin implementation, start with the reusable resources identified above: `scripts/`, `references/`, and `assets/` files. Note that this step may require user input. For example, when implementing a `brand-guidelines` skill, the user may need to provide brand assets or templates to store in `assets/`, or documentation to store in `references/`.

Added scripts must be tested by actually running them to ensure there are no bugs and that the output matches what is expected. If there are many similar scripts, only a representative sample needs to be tested to ensure confidence that they all work while balancing time to completion.

Delete any unused resource files or directories that are not needed for the skill.

#### Update SKILL.md

**Writing Guidelines:** Prefer imperative/infinitive form. Explain the underlying reasoning (**why** a constraint or step matters) rather than relying on heavy-handed `MUST`s or `NEVER`s in ALL-CAPS. LLMs reason and execute far more effectively when given clear rationale.

##### Frontmatter

Write the YAML frontmatter with `name` and `description`:

- `name`: The skill name in kebab-case, equal to the directory name.

- `description`: The primary triggering mechanism for the skill. The router sees only `name` and `description` when deciding whether to load the skill, so the description is a trigger contract, not an abstract. Every description follows this shape:

  ```yaml
  ---
  name: my-skill
  description: >-
    <Capability statement in third person, present tense, one or two
    sentences, naming what the skill produces or operates on.> Use when
    <the user intents, phrasings, and situations that should trigger it, as
    a comma list>. Don't use for <a neighboring intent> (use <other-skill>
    instead).
  ---
  ```

  Rules, each of which `lint_skill.py` checks:

  - Write the value as a `>-` folded block scalar. It wraps at 80 columns and tolerates an unquoted `: ` inside the text, which breaks plain scalars.
  - Open with a third-person capability statement (`Reviews ...`, `Merges ...`, `Renames ...`), not an imperative (`Create ...`) or a noun phrase (`Guide for ...`). In a catalog of fifty entries an imperative reads as a standing order.
  - Include a `Use when ...` clause that lists the user's own phrasings and situations. Be slightly pushy: models under-trigger when a request is implicit, so name synonyms and contexts ("even if the user does not say 'dashboard'"). All when-to-use text lives here, never in a body section, because the body loads only after the skill has already triggered.
  - Add `Don't use for ... (use <skill> instead)` when a neighboring skill could claim the same request. Name the other skill only if it ships alongside this one; a public skill must not point at a private one.
  - Stay between 200 and 800 characters. Under 200 the router has too little to match on; 1024 is a hard platform limit and the linter errors there.
  - Flags may appear as bare names (`Flags: --fast, --panel`). Do not gloss them, list subcommands, or summarize the instructions: that invites running the command without reading the body.
  - Write in third person. No `you`, `we`, or `I` outside quoted user phrasings.
  - No puffery (`comprehensive`, `robust`, `seamless`, `powerful`, `master`, `effective`) and no em-dashes. Say what the skill does.
  - The `init_skill.py` placeholder is shorter than 200 characters by design and warns until it is filled in.

Allowed frontmatter keys are `name`, `description`, `license`, `compatibility`, `metadata`, and `allowed-tools`. Do not add others; no host reads them and they cost tokens in every prompt.

##### Body

Write instructions for using the skill and its bundled resources.

### Step 5: Linting and Validating the Skill

Before packaging or publishing, or when committing the skill files, always validate the skill first using `scripts/lint_skill.py`:

```bash
python3 scripts/lint_skill.py <path/to/skill-folder>
```

Or run it across all skills in a skills directory:

```bash
python3 scripts/lint_skill.py <path/to/skills-directory>
```

The linting script verifies:

1. **Frontmatter syntax & fields**: Ensures valid YAML containing `name` and `description` plus, at most, `license`, `compatibility`, `metadata`, and `allowed-tools`.
1. **Naming matching**: Confirms `name` matches the directory folder name.
1. **Description quality**: Enforces the trigger-contract template above: `>-` scalar, third-person opener, a `Use when` clause, 200 to 800 characters (error at 1024), no first or second person outside quotes, no flag glosses, no puffery or em-dashes, and no `When to use` section left in the body.
1. **Structure & clutter**: Checks for disallowed auxiliary files (e.g. `INSTALLATION_GUIDE.md`, `CHANGELOG.md`) and unrecognized subdirectories.
1. **Link integrity**: Validates relative Markdown links to ensure target files exist on disk.

Directory scans skip skills whose directory is a symlink (skills maintained elsewhere); pass such a skill's path directly to lint it anyway. Fix any reported errors before using or sharing the skill.

### Step 6: Iterate

After testing the skill, users may request improvements. Often this happens right after using the skill, with fresh context of how the skill performed.

**Iteration workflow:**

1. Use the skill on real tasks
1. Notice struggles or inefficiencies
1. Identify how SKILL.md or bundled resources should be updated
1. Implement changes and test again
