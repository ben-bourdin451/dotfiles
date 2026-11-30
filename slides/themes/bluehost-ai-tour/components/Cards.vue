<script setup lang="ts">
import { computed, useSlots } from 'vue'

const slots = useSlots()
const count = computed(() => slots.default?.().filter(n => typeof n.type !== 'symbol').length ?? 0)
</script>

<template>
  <div class="bh-cards" :class="`bh-cards-${count}`">
    <slot />
  </div>
</template>
