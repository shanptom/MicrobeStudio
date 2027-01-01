// Show a spinner inside a button from the click until the server has finished.
// Done in the browser because server messages only arrive after the work is done.
(function () {
  var slow = ['process_files', 'load_demo', 'apply_filter', 'go_analysis', 'run_permanova',
    'create_transenv', 'run_rda', 'run_corr', 'run_mantel_analysis', 'run_scatter', 'run_tsne', 'run_indicator_analysis'];
  function clear() { $('.ms-busy').removeClass('ms-busy loading').removeAttr('aria-busy'); }
  $(document).on('click', slow.map(function (id) { return '#' + id; }).join(','), function () {
    if (!window.Shiny || !Shiny.shinyapp || !Shiny.shinyapp.isConnected()) return;
    $(this).addClass('ms-busy loading').attr('aria-busy', 'true');
  });
  $(document).on('shiny:idle shiny:disconnected', clear);
})();
