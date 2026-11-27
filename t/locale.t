#!/usr/bin/env perl
BEGIN {
    if ( !$ENV{SYS_CMD_TEST_C_LOCALE} ) {
        local $ENV{LC_ALL}                = 'C';
        local $ENV{LANG}                  = 'C';
        local $ENV{LANGUAGE}              = 'C';
        local $ENV{SYS_CMD_TEST_C_LOCALE} = 1;
        exec $^X, ( map { "-I$_" } grep { !ref && -d $_ } @INC ), $0, @ARGV
          or die "cannot re-exec under the C locale: $!";
    }
}

use v5.18;
use warnings;

use lib 't/lib';

use Encode::Locale     qw[$ENCODING_LOCALE];
use Sys::Cmd           qw[run];
use Sys::Cmd::TestUtil qw[info_cmd no_utf8];
use Test2::V0;

diag "C locale encoding is '$ENCODING_LOCALE'";

SKIP: {
    skip 'C locale is UTF-8 on this system', 5 if !no_utf8();

    my @info = info_cmd();
    my $cmd  = Sys::Cmd->new( cmd => [@info] );
    is( $cmd->encoding, $ENCODING_LOCALE, 'encoding from the C locale' );

    my ( $out, $err, $exit );
    ok(
        no_warnings {
            run(
                @info, 'arg',
                {
                    env  => { LOCALE_CHECK => 'plain' },
                    out  => \$out,
                    err  => \$err,
                    exit => \$exit,
                }
            );
        },
        'run under the C locale'
    );
    like( $out, qr/LOCALE_CHECK/, 'environment passed under the C locale' );
    like( $out, qr/arg/,          'arguments passed under the C locale' );
    is( $err,  '', 'no stderr under the C locale' );
    is( $exit, 0,  'clean exit under the C locale' );
}

done_testing();
