<script setup lang="ts">
import lockup from '../assets/lockup.png'

defineProps<{ name?: string, role?: string, image?: string }>()
</script>

<template>
  <div class="slidev-layout bh-hero bh-speaker">
    <img :src="lockup" class="bh-speaker-lockup" alt="Small Business AI Builder Tour">
    <div class="bh-speaker-title">
      <slot />
    </div>
    <div class="bh-speaker-photo">
      <img v-if="image" :src="image" :alt="name ?? ''">
    </div>
    <div v-if="name" class="bh-speaker-name">{{ name }}</div>
    <div v-if="role" class="bh-speaker-role">{{ role }}</div>
  </div>
</template>

<style scoped>
.bh-speaker-lockup {
  position: absolute;
  left: 50px;
  top: 100px;
  width: 379px;
}

.bh-speaker-title {
  position: absolute;
  left: 50px;
  top: 236px;
  width: 440px;
}

.bh-speaker-title :deep(h1) {
  font-size: 44px;
  line-height: 1.3;
  font-weight: 700;
  letter-spacing: -0.01em;
  margin: 0;
}

.bh-speaker-photo {
  position: absolute;
  left: 652px;
  top: 100px;
  width: 242px;
  height: 235px;
  border-radius: 24px;
  background: var(--bh-blue);
  overflow: hidden;
}

.bh-speaker-photo img {
  width: 100%;
  height: 100%;
  object-fit: cover;
}

.bh-speaker-name,
.bh-speaker-role {
  position: absolute;
  right: 66px;
  width: 400px;
  text-align: right;
}

.bh-speaker-name {
  top: 372px;
  font-size: 28px;
  line-height: 1.25;
  font-weight: 700;
  color: #fff;
}

.bh-speaker-role {
  top: 412px;
  font-size: 20px;
  line-height: 1.35;
  color: var(--bh-orange);
}
</style>
