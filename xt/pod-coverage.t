use Test::More;
eval "use Test::Pod::Coverage 1.00";
plan skip_all => "Test::Pod::Coverage 1.00 required for testing POD coverage"
  if $@;
my $trustparents = {
    coverage_class => 'Pod::Coverage::CountParents',
    also_private   =>
      [ qr/^BUILD$/, qr/^(?:new|cmd|log_any|has__ret|has_exit)$/, ],
};
all_pod_coverage_ok($trustparents);
