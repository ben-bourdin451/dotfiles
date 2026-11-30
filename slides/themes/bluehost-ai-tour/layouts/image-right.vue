<script setup lang="ts">
defineProps<{ eyebrow?: string, image?: string }>()
</script>

<template>
  <div class="slidev-layout image-right bh-content">
    <div v-if="eyebrow" class="eyebrow">{{ eyebrow }}</div>
    <div class="bh-split">
      <slot />
    </div>
    <div class="bh-split-image">
      <img v-if="image" :src="image" alt="">
    </div>
    <TourFooter />
  </div>
</template>

<style scoped>
.bh-split {
  width: 410px;
}

.bh-split-image {
  position: absolute;
  left: 460px;
  top: 140px;
  width: 463px;
  height: 332px;
  border-radius: 17px;
  background: var(--bh-ink);
  overflow: hidden;
}

.bh-split-image img {
  width: 100%;
  height: 100%;
  object-fit: cover;
}
</style>
