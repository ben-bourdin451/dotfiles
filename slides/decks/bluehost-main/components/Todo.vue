<template>
  <span class="todo"><slot /></span>
</template>

<style scoped>
.todo {
  display: inline-block;
  border: 1px dashed var(--bh-orange);
  border-radius: 6px;
  padding: 0 6px;
  color: var(--bh-orange);
  font-style: italic;
}

.todo::before {
  content: 'TODO: ';
  font-style: normal;
  font-weight: 700;
}
</style>
