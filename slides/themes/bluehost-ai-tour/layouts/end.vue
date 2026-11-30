<script setup lang="ts">
import lockup from '../assets/lockup.png'
</script>

<template>
  <div class="slidev-layout bh-hero bh-end">
    <Squares variant="end" />
    <img :src="lockup" class="bh-end-lockup" alt="Small Business AI Builder Tour">
    <div class="bh-end-body">
      <slot />
    </div>
  </div>
</template>

<style scoped>
.bh-end {
  background: var(--bh-gradient-end);
}

.bh-end-lockup {
  position: absolute;
  left: 543px;
  top: 356px;
  width: 350px;
}

.bh-end-body {
  position: absolute;
  left: 63px;
  top: 352px;
  width: 400px;
  font-size: 16px;
  line-height: 1.5;
  color: #fff;
}

.bh-end-body :deep(h1) {
  position: absolute;
  left: -13px;
  top: -192px;
  font-size: 64px;
  line-height: 1.2;
  font-weight: 700;
  letter-spacing: -0.02em;
  margin: 0;
  white-space: nowrap;
}

.bh-end-body :deep(h2) {
  font-size: 28px;
  line-height: 1.3;
  font-weight: 600;
  margin: 0 0 8px;
}

.bh-end-body :deep(p) {
  margin: 0;
}
</style>
