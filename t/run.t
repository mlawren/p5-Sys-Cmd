#!/usr/bin/env perl
use v5.18;
use warnings;

use lib 't/lib';

use Sys::Cmd           qw[run];
use Sys::Cmd::TestUtil qw[info_cmd no_utf8];
use Test2::V0;

my @info    = info_cmd();
my $no_utf8 = no_utf8();
my $errstr  = 'Parachute Please!' . ( $no_utf8 ? '' : ' ✈️' );

subtest 'return values' => sub {
    my $out = run(@info);
    like( $out, qr/\$info =/, 'scalar context returns output' );

    my @lines = run(@info);
    ok( @lines > 1, 'list context returns lines' );
    like( join( '', @lines ), qr/\$info =/, 'list output contains the dump' );
};

subtest 'empty array input' => sub {
    my $out = run( $^X, '-e', 'print <STDIN>', { input => [] } );
    is( $out, '', 'empty array writes no input' );
};

subtest 'shared env after failed encode' => sub {
    my $env = {
        FIRST_ENV  => 'one',
        SECOND_ENV => 'two',
        THIRD_ENV  => 'three',
    };
    my @order = keys %$env;
    my $first = $order[0];
    my $bad   = $order[1];
    my $orig  = \&Sys::Cmd::encode;

    local *Sys::Cmd::encode = sub {
        die "bad encode: $_[1]\n" if defined $_[1] && $_[1] eq $bad;
        goto &$orig;
    };

    my $err = dies { run( @info, { env => $env } ) };
    like( $err, qr/^bad encode: \Q$bad\E/m, 'encode failure reported' );

    delete $env->{$bad};

    my $out = run( @info, { env => $env } );
    like(
        $out,
        qr/'\Q$first\E' => '\Q$env->{$first}\E'/,
        'shared env keeps the first entry'
    );
};

subtest 'output refs' => sub {
    my ( $out, $err, $exit ) = ( undef, undef, undef );

    ok(
        no_warnings {
            run( @info, { out => \$out, err => \$err, exit => \$exit } );
        },
        'no warnings on clean run'
    );
    like( $out, qr/\$info =/, 'output captured in \$out' );
    is( $err,  '', 'stderr empty' );
    is( $exit, 0,  'exit value captured' );
};

subtest 'stderr handling' => sub {
    my $warnings = warning {
        run( @info, { env => { SYS_CMD_ERR => $errstr } } );
    };
    like( $warnings, qr/\Q$errstr\E/, 'stderr raises a warning' );

    my $err;
    $warnings = warning {
        run( @info, { env => { SYS_CMD_ERR => $errstr }, err => \$err } );
    };
    is( $warnings, undef,       'err ref suppresses the warning' );
    is( $err,      "$errstr\n", 'stderr captured in \$err' );
};

subtest 'exit handling' => sub {
    my $exception = dies {
        run( @info, { env => { SYS_CMD_EXIT => 3 } } );
    };
    like( $exception, qr/Non-zero exit/, 'non-zero exit raises an exception' );

    my ( $exit, $err );
    my $warnings = warning {
        run(
            @info,
            {
                env  => { SYS_CMD_EXIT => 3, SYS_CMD_ERR => $errstr },
                exit => \$exit,
                err  => \$err,
            }
        );
    };
    is( $warnings, undef, 'exit and err refs suppress warnings' );
    is( $exit,     3,     'exit value captured on failure' );
    like( $err, qr/\Q$errstr\E/, 'stderr captured on failure' );
};

done_testing();
