use v5.18;
use warnings;

use Devel::Cover::DB;
use List::Util qw[max];
use Test2::Require::AuthorTesting;
use Test2::V0;

# Regenerate the database after changing the sources or tests:
#
#   make
#   cover -delete
#   HARNESS_PERL_SWITCHES='-MDevel::Cover=-db,cover_db' prove -lr t
#   cover -report text
#
# The 'make' step is needed because Devel::Cover reports on blib/lib.

my @sources   = glob 'lib/Sys/*.pm lib/Sys/Cmd/*.pm';
my @database  = glob 'cover_db/cover.*';
my $src_mtime = @sources  ? max( map { ( stat $_ )[9] } @sources )  : 0;
my $db_mtime  = @database ? max( map { ( stat $_ )[9] } @database ) : 0;

unless ( @database and $db_mtime >= $src_mtime ) {
    diag 'Coverage database is missing or older than lib/; Regenerate it:';
    diag '   make';
    diag '   cover -delete';
    diag q{   HARNESS_PERL_SWITCHES='-MDevel::Cover=-db,cover_db' prove -lr t};
    diag '   cover -report text';
    ok( 0, 'fresh coverage database' );
    done_testing;
    exit;
}

my %threshold = (
    statement  => 95,
    branch     => 79,
    condition  => 60,
    subroutine => 94,
    total      => 85,
);

my $db = Devel::Cover::DB->new( db => 'cover_db' );
$db->calculate_summary(
    force => 1,
    map { $_ => 1 } qw[statement branch condition subroutine pod time]
);

for my $criterion ( sort keys %threshold ) {
    my $summary = $db->summary( 'Total', $criterion );
    ok( $summary, "$criterion was measured" );
    my $percent = $summary->{percentage} // 0;
    ok(
        $percent >= $threshold{$criterion},
        sprintf '%s coverage %.1f%% >= %d%%',
        $criterion, $percent, $threshold{$criterion}
    );
}

done_testing();
