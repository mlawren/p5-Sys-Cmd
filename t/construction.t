#!/usr/bin/env perl
use v5.18;
use warnings;

use lib 't/lib';

use Encode::Locale     qw[$ENCODING_LOCALE];
use Sys::Cmd           qw[run];
use Sys::Cmd::TestUtil qw[info_cmd temp_dir];
use Test2::V0;

my ($perl) = info_cmd();
my $dir = temp_dir();

subtest 'new with all options' => sub {
    my ( $out, $err, $exit ) = ( 'out', 'err', 9 );
    my $cmd = Sys::Cmd->new(
        cmd      => [ $perl, 'arg' ],
        dir      => $dir,
        env      => { SYS_CMD => 'Sys::Cmd' },
        encoding => 'UTF-8',
        input    => '',
        out      => \$out,
        err      => \$err,
        exit     => \$exit,
    );

    isa_ok( $cmd, 'Sys::Cmd' );
    is( $cmd->cmd,       [ $perl, 'arg' ],          'cmd' );
    is( $cmd->dir,       $dir,                      'dir' );
    is( $cmd->env,       { SYS_CMD => 'Sys::Cmd' }, 'env' );
    is( $cmd->encoding,  'UTF-8',                   'encoding' );
    is( $cmd->input,     '',                        'input' );
    is( ${ $cmd->out },  'out',                     'out ref' );
    is( ${ $cmd->err },  'err',                     'err ref' );
    is( ${ $cmd->exit }, 9,                         'exit ref' );

    for my $attr (qw[cmd dir encoding env err exit input out]) {
        like( dies { $cmd->$attr('changed') },
            qr/read-only/, "$attr is read-only" );
    }
};

subtest 'new defaults' => sub {
    my $cmd = Sys::Cmd->new( cmd => [$perl] );

    is( $cmd->dir,      undef,            'dir' );
    is( $cmd->env,      undef,            'env' );
    is( $cmd->encoding, $ENCODING_LOCALE, 'locale encoding' );
    is( $cmd->input,    undef,            'input' );
    is( $cmd->out,      undef,            'out' );
    is( $cmd->err,      undef,            'err' );
    is( $cmd->exit,     undef,            'exit' );
};

subtest 'coderef command' => sub {
    my $code = sub { 1 };
    my $cmd  = Sys::Cmd->new( cmd => [ $code, 'arg' ] );

    is( $cmd->cmd,      [ $code, 'arg' ], 'coderef kept in cmd' );
    is( $cmd->_coderef, $code,            '_coderef is the supplied coderef' );
};

subtest 'invalid constructor arguments' => sub {
    like(
        dies { Sys::Cmd->new() },
        qr/required initial argument\(s\): cmd/,
        'missing cmd'
    );
    like(
        dies { Sys::Cmd->new( cmd => undef ) },
        qr/cmd must be ARRAYREF/,
        'undefined cmd'
    );
    like(
        dies { Sys::Cmd->new( cmd => [] ) },
        qr/Missing cmd elements/,
        'empty cmd'
    );
    like(
        dies { Sys::Cmd->new( cmd => [ $perl, undef ] ) },
        qr/cmd array cannot contain undef elements/,
        'undef cmd element'
    );
    like(
        dies { Sys::Cmd->new( cmd => [$perl], dir => 'nothere' ) },
        qr/directory not found/,
        'missing working directory'
    );
    like(
        dies { Sys::Cmd->new( cmd => [$perl], env => [] ) },
        qr/env must be HASHREF/,
        'env must be a hashref'
    );
    like(
        dies { Sys::Cmd->new( cmd => [$perl], encoding => 'not-an-encoding' ) },
        qr/Unknown Encoding/,
        'unknown encoding'
    );
};

subtest 'command list parsing' => sub {
    like(
        dies { run() },
        qr/required initial argument\(s\): cmd/,
        'no command'
    );
    like(
        dies { run(undef) },
        qr/cmd array cannot contain undef elements/,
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

subtest 'unexpected options' => sub {
    like(
        warning { Sys::Cmd->new( cmd => [$perl], bogus => 1 ) },
        qr/unexpected argument 'bogus'/,
        'unknown option warns'
    );
    like(
        warning {
            Sys::Cmd->new( cmd => [$perl], mock => sub { 1 } )
        },
        qr/unexpected argument 'mock'/,
        'removed mock option is just an unknown option'
    );
};

done_testing();
