<template>
  <div class="slidev-layout bh-hero bh-section">
    <Squares variant="title" />
    <div class="bh-section-body">
      <slot />
    </div>
    <TourFooter />
  </div>
</template>

<style scoped>
.bh-section-body {
  position: absolute;
  left: 32px;
  top: 183px;
  width: 688px;
  height: 156px;
  display: flex;
  flex-direction: column;
  justify-content: center;
}

.bh-section-body :deep(h1) {
  font-size: 60px;
  line-height: 1.08;
  font-weight: 700;
  letter-spacing: -0.02em;
  margin: 0;
}

.bh-section-body :deep(p) {
  font-size: 20px;
  color: var(--bh-sky);
  margin: 12px 0 0;
}
</style>
