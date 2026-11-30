<script setup lang="ts">
import lockup from '../assets/lockup.png'
</script>

<template>
  <div class="slidev-layout bh-hero bh-intro">
    <Squares variant="title" />
    <img :src="lockup" class="bh-intro-lockup" alt="Small Business AI Builder Tour">
    <div class="bh-intro-body">
      <slot />
    </div>
  </div>
</template>

<style scoped>
.bh-intro-lockup {
  position: absolute;
  left: 50px;
  top: 123px;
  width: 370px;
}

.bh-intro-body {
  position: absolute;
  left: 50px;
  top: 270px;
  width: 640px;
}

.bh-intro-body :deep(h1) {
  font-size: 48px;
  line-height: 1.15;
  font-weight: 700;
  letter-spacing: -0.02em;
  margin: 0 0 12px;
}

.bh-intro-body :deep(p) {
  font-size: 20px;
  line-height: 1.35;
  color: var(--bh-sky);
  margin: 0;
}
</style>
