# TodoMVC Test Plan

## Application Overview

The tests cover todo creation, completion and reactivation, filtering, clearing completed items, and deletion in the TodoMVC demo at https://demo.playwright.dev/todomvc/. Each test starts with a fresh browser state. This plan lists implemented test files only, not unimplemented scenarios.

## Test Scenarios

**Seed:** `tests/seed.spec.ts`

### 1.2. Create a single todo item

**File:** `tests/add-new-todo.spec.ts`

Type a valid todo into the new-todo input and press Enter. Verify the new item appears in the list. The count should show "1 item left" and the input should clear (assertion improvements tracked in #194).

### 2.1. Complete and reactivate a single todo

**File:** `tests/mark-todo-complete.spec.ts`

Create a todo and mark it as completed. Verify that its checkbox is checked and that the counter shows "0 items left". The "Clear completed" button should appear, and unchecking the todo should restore the active state (assertion improvements tracked in #194).

### 2.2. Filter todos by Active and Completed

**File:** `tests/filter-todos.spec.ts`

Create two todos and complete one. Select Active and verify the active item is visible; select Completed and verify the completed item is visible. Stronger filter assertions are tracked in #83.

### 2.4. Clear completed items while keeping active items

**File:** `tests/clear-completed-todos.spec.ts`

Create two todos, complete one, and select "Clear completed". Verify the active item remains visible. Stronger removal assertions are tracked in #83.

### 3.4. Delete a todo using the row delete control

**File:** `tests/delete-todo.spec.ts`

Create a todo, hover its row, and select Delete. Verify the new-todo input remains visible. Stronger list and counter assertions are tracked in #83.
