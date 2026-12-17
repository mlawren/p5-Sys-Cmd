#!/usr/bin/env perl
use v5.18;
use warnings;

use lib 't/lib';

use Encode             qw[decode encode];
use POSIX              qw[WNOHANG _exit];
use Sys::Cmd           qw[run];
use Sys::Cmd::TestUtil qw[info_cmd no_utf8];
use Test2::V0;

my @info    = info_cmd();
my $perl    = $info[0];
my $no_utf8 = no_utf8();
my $errstr  = 'Parachute Please!' . ( $no_utf8 ? '' : ' ✈️' );

subtest 'command list parsing' => sub {
    like( dies { run() }, qr/Require non-zero length \@cmd/, 'no command' );
    like(
        dies { run(undef) },
        qr/arguments must be defined/,
        'undefined command'
    );
};

subtest 'multiple option hashrefs' => sub {
    my $out = run(
        $perl,
        '-e',
        'print $ENV{A}, ":", $ENV{B}, ":", <STDIN>',
        { env   => { A => 'one' } },
        { env   => { A => 'override', B => 'two' }, input => 'first' },
        { input => 'second' },
    );
    is( $out, 'override:two:second', 'options merged in order' );

    is( run( $perl, '-e', 'print "ok"', {}, {} ),
        'ok', 'empty option hashrefs are allowed' );
};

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

SKIP: {
    skip 'fork-based timeout check is unreliable on Win32', 2
      if $^O eq 'MSWin32';

    my $pid = fork();
    die "fork: $!" unless defined $pid;

    if ( !$pid ) {
        my @input = map { ( 'x' x 1024 ) . "\n" } 1 .. 200;
        my $out   = run(
            $^X, '-e',
            'print "got: $_" while <STDIN>',
            { input => \@input, err => \my $err }
        );
        _exit( ( () = $out =~ /^got: /mg ) == 200 ? 0 : 1 );
    }

    my $done;
    for ( 1 .. 100 ) {
        $done = waitpid( $pid, WNOHANG );
        last if $done;
        select undef, undef, undef, 0.1;
    }

    my $timed_out = !$done;
    kill 9, $pid if $timed_out;
    waitpid( $pid, 0 ) if $timed_out;

    ok( !$timed_out, 'run completes with large input and output' );
    is( $?, 0, 'all input lines echoed' ) if !$timed_out;
}

subtest 'input is encoded' => sub {
    my $text = "caf\x{e9}\n";
    my $out  = run(
        $^X, '-e',
        'binmode STDIN; print unpack "H*", do { local $/; <STDIN> }',
        { encoding => 'UTF-8', input => $text }
    );

    is( $out, unpack( 'H*', encode( 'UTF-8', $text ) ), 'input encoded' );
};

subtest 'UTF-8 character input is encoded' => sub {
    my $text = decode( 'UTF-8', "caf\x{c3}\x{a9}\n" );
    my $want = unpack 'H*', encode( 'UTF-8', $text );
    my $code = 'binmode STDIN; print unpack "H*", do { local $/; <STDIN> }';

    is( run( $^X, '-e', $code, { encoding => 'UTF-8', input => $text } ),
        $want, 'scalar input encoded' );
    is( run( $^X, '-e', $code, { encoding => 'UTF-8', input => [$text] } ),
        $want, 'array input encoded' );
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
