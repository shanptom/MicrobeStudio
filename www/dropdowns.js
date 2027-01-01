// Dropdown menus are drawn on top of the page, not inside the scrolling side
// panel that used to cut them off, and open upwards when there is no room below.
(function () {
  function patch() {
    if (!window.Selectize || Selectize.prototype._msPatched) return;
    var proto = Selectize.prototype, setup = proto.setup;
    proto._msPatched = true;
    proto.setup = function () {
      this.settings.dropdownParent = 'body';
      setup.apply(this, arguments);
      this.$dropdown.data('msOwner', this);
    };
    proto.positionDropdown = function () {
      var box = this.$control[0].getBoundingClientRect(), gap = 4, edge = 8;
      var below = window.innerHeight - box.bottom - gap - edge, above = box.top - 60 - gap;
      var content = this.$dropdown_content;
      content.css('max-height', '');
      this.$dropdown.css({ position: 'fixed', width: box.width, left: box.left, margin: 0, top: 0, bottom: 'auto' });
      var chrome = this.$dropdown.outerHeight() - content.outerHeight();
      var want = this.$dropdown.outerHeight(), up = want > below && above > below;
      content.css('max-height', Math.max(80, Math.min(content.outerHeight(), (up ? above : below) - chrome)));
      this.$dropdown.css(up
        ? { top: 'auto', bottom: window.innerHeight - box.top + gap }
        : { top: box.bottom + gap, bottom: 'auto' });
    };
  }
  function eachMenu(fn) {
    $('body > .selectize-dropdown').each(function () {
      var owner = $(this).data('msOwner');
      if (owner) fn(owner, $(this));
    });
  }
  patch();
  document.addEventListener('DOMContentLoaded', patch);
  // Follow the input while the page or side panel scrolls
  window.addEventListener('scroll', function (e) {
    if (e.target.closest && e.target.closest('.selectize-dropdown')) return;
    eachMenu(function (s) { if (s.isOpen) s.positionDropdown(); });
  }, true);
  // Remove menus whose input Shiny has replaced
  $(document).on('shiny:value shiny:idle', function () {
    eachMenu(function (s, $menu) { if (!document.documentElement.contains(s.$control[0])) $menu.remove(); });
  });
})();
