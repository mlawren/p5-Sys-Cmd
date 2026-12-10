#perl
use strict;
use warnings;
use FindBin;
use Test2::V0;
use Test2::Require::AuthorTesting;
use Test2::Require::Module 'Dpkg::Version';

my $root     = "$FindBin::Bin/../..";
my $makefile = "$root/Makefile.PL";
my $dch      = "$root/debian/changelog";

skip_all('Not on Debian') unless -e "/etc/debian_version";

open my $fh, '<', $makefile or die "cannot read $makefile: $!\n";
my $make_version;
while ( my $line = <$fh> ) {
    if ( $line =~ /^\s*VERSION\s*=>\s*(['"])(v?[^'"]+)\1/ ) {
        $make_version = $2;
        last;
    }
}
close $fh;
ok defined $make_version, "Makefile.PL version ($make_version)";
$make_version =~ s/^v//;

open my $ch, '-|', 'dpkg-parsechangelog', '-l', $dch, '-S', 'Version'
  or die "cannot run dpkg-parsechangelog: $!\n";
my $deb_version = <$ch>;
close $ch or die "dpkg-parsechangelog failed\n";
chomp $deb_version;
ok defined $deb_version && length $deb_version,
  "debian/changelog version ($deb_version)";
my $expected = Dpkg::Version->new($deb_version)->version;

is $make_version, $expected, "Versions match";

done_testing();
