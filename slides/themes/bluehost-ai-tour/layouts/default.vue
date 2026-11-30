<script setup lang="ts">
defineProps<{ eyebrow?: string, squares?: boolean }>()
</script>

<template>
  <div class="slidev-layout default bh-content">
    <Squares v-if="squares" variant="corner" />
    <div v-if="eyebrow" class="eyebrow">{{ eyebrow }}</div>
    <slot />
    <TourFooter />
  </div>
</template>
