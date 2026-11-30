<script setup lang="ts">
import lockup from '../assets/lockup.png'

defineProps<{ city?: string }>()
</script>

<template>
  <div class="slidev-layout bh-hero bh-cover">
    <Squares variant="cover" />
    <TourLockup v-if="city" :city="city" class="bh-cover-city" />
    <img
      v-else
      :src="lockup"
      class="bh-cover-global"
      alt="Small Business AI Builder Tour. Learn. Leverage. Launch. Presented by Bluehost"
    >
    <div class="bh-cover-body">
      <slot />
    </div>
  </div>
</template>

<style scoped>
.bh-cover-global {
  position: absolute;
  left: 182px;
  top: 177px;
  width: 607px;
}

.bh-cover-city {
  position: absolute;
  left: 193px;
  top: 157px;
  width: 574px;
}

.bh-cover-body {
  position: absolute;
  left: 345px;
  top: 400px;
  right: 120px;
  font-size: 18px;
}
</style>
