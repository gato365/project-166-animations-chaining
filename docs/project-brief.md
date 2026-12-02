# Project: Next Generation of animatedplyr

The brief this repository was built from, kept for reference.

## 1. Background

Locate my existing animation package project (I believe it is Project 160 or Project 165). Review the existing source code, documentation, JavaScript and HTML architecture, test cases, and vignettes before beginning development.

There are now two separate directions for this research:

- **Publication:** Complete the existing version of the package for submission to JOSS. This version displays animations in the Viewer and does not require chaining.
- **Technology advancement:** Develop a new version of the technology that supports chained dplyr operations and displays animations directly below executed R code.

These two directions should remain independent so that new software development does not delay the JOSS publication.

## 2. Project Setup

- Create a new project directory for this work.
- Use the existing animation package as the foundation.
- Preserve the original project and its functionality.
- Identify which existing components can be reused.
- Document the architectural changes necessary to support chaining.
- Avoid rebuilding components that already work correctly.

## 3. Primary Objective

Develop an R package that allows users to write traditional dplyr code and add a single `animate()` function at the end of a pipeline.

For example:

```r
df |>
  select(mpg, hp, wt) |>
  mutate(kpl = 4.4 * mpg) |>
  filter(hp > 10) |>
  filter(wt < 1.7) |>
  animate()
```

The animation should display each data transformation sequentially, allowing the user to understand how the original dataset becomes the final dataset.

The user should not have to manually create an animation for each individual function.

Investigate how to capture the intermediate transformations while preserving standard dplyr syntax. A regular data frame passed into `animate()` will not necessarily contain its transformation history, so determine how that history can be captured reliably.

## 4. Animation Display

The animation should appear directly below the executed code chunk rather than exclusively in a separate Viewer window.

Investigate support for:

- Positron
- RStudio
- Quarto documents
- R Markdown documents
- Rendered HTML documents

Use HTML, CSS, and JavaScript to produce interactive animations.

The animation should include:

- Play and pause controls.
- Previous and next transformation controls.
- Restart functionality.
- Adjustable animation speed.
- The current line of code being executed.
- The current step number.
- The dimensions of the dataset before and after each transformation.
- The ability to inspect intermediate datasets.

## 5. Scope of dplyr Functions

Ideally, develop a generalizable architecture that supports chaining across any dplyr verb.

First, investigate whether this is technically feasible without creating a separate, highly specialized implementation for every function.

If this is too ambitious, limit the initial implementation to the following core operations:

- `select()`
- `filter()`
- `mutate()`
- `arrange()`, including `desc()`
- `group_by()`
- `summarize()`

Treat grouping and summarization as a related instructional operation while supporting their individual behavior.

The architecture should allow additional functions to be incorporated later without requiring a complete redesign.

## 6. Chaining Requirements

The package should support:

- Repeated use of the same function.
- Different combinations of supported functions.
- Arbitrary ordering of supported functions when valid.
- Pipelines containing at least eight transformations.
- Grouped data transformations.
- Intermediate dataset inspection.

Do not impose an arbitrary maximum number of transformations unless there is a documented technical reason.

Each transformation should produce an animation that accurately represents what happened to the data.

## 7. Testing and Validation

Develop a comprehensive testing framework that evaluates both computational correctness and animation correctness.

Include test cases involving:

- Missing values.
- Duplicate observations.
- Empty datasets.
- Single-row datasets.
- Multiple grouping variables.
- Ascending and descending arrangements.
- Multiple filtering conditions.
- Newly created and modified variables.
- Repeated transformations.
- Invalid operations.
- Long pipelines.

For every supported pipeline, verify that the intermediate and final datasets match the results produced by standard dplyr operations.

Also verify that the animations accurately represent those transformations rather than simply displaying the correct final dataset.

## 8. Documentation

Create documentation that explains:

- How the animation engine works.
- How intermediate transformations are captured.
- How R communicates with HTML and JavaScript.
- How animations are displayed below code chunks.
- How new dplyr verbs can be supported.
- Current technical limitations.

Create working vignettes demonstrating single transformations, short pipelines, longer pipelines, grouped transformations, and edge cases.

## 9. Long-Term Vision

This project is not exclusively an educational tool. It should explore a new way for humans to interact with code and data.

As AI systems increasingly generate data transformation code, users need mechanisms for understanding, inspecting, and verifying what that code actually does.

The animation technology should eventually allow users to:

- Understand AI-generated data transformations.
- Identify unexpected changes to datasets.
- Recognize potentially overlooked edge cases.
- Inspect intermediate results.
- Modify their code based on visual feedback.

The broader objective is to make data transformations visible, transparent, and understandable.

## 10. Development Procedure

Before implementing major changes:

1. Locate and evaluate the existing project.
2. Identify reusable components.
3. Investigate different approaches to capturing chained transformations.
4. Determine whether general dplyr support is feasible.
5. Identify technical limitations regarding inline animation displays.
6. Propose a development architecture.
7. Create a minimal working prototype.
8. Expand the prototype incrementally.
9. Develop and run comprehensive tests.
10. Document all architectural decisions and limitations.

Do not assume that the desired functionality is technically straightforward. If a requirement is unrealistic, explain why, propose alternatives, and continue developing the most practical solution.

Prioritize a sustainable, extensible architecture over temporary workarounds.
