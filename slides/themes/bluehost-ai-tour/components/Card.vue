<script setup lang="ts">
defineProps<{ title?: string }>()
</script>

<template>
  <div class="bh-card">
    <h3 v-if="title" class="bh-card-title">{{ title }}</h3>
    <slot />
  </div>
</template>
