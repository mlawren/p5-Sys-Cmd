#!/usr/bin/env perl
use v5.18;
use warnings;

use lib 't/lib';

use File::Spec;
use Sys::Cmd           qw[syscmd];
use Sys::Cmd::TestUtil qw[info_cmd temp_dir];
use Test2::V0;

my ( $perl, $info ) = info_cmd();
my $dir = temp_dir();

subtest 'valid construction' => sub {
    my ( $out, $err, $exit ) = ( 'out', 'err', 9 );
    my $cmd = syscmd(
        $perl, 'arg',
        {
            dir      => $dir,
            env      => { SYS_CMD => 'Sys::Cmd' },
            encoding => 'UTF-8',
            input    => '',
            out      => \$out,
            err      => \$err,
            exit     => \$exit,
        }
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
    is( $cmd->log_any,   undef,                     'no log_any override' );

    for my $attr (qw[cmd dir encoding env err exit input log_any out]) {
        like( dies { $cmd->$attr('changed') },
            qr/read-only/, "$attr is read-only" );
    }
};

subtest 'coderef command' => sub {
    my $code = sub { 1 };
    my $cmd  = syscmd( $code, 'arg' );

    is( $cmd->cmd,      [ $code, 'arg' ], 'coderef kept in cmd' );
    is( $cmd->_coderef, $code,            '_coderef is the supplied coderef' );
};

subtest 'invalid arguments' => sub {
    like( dies { syscmd() },      qr/must be defined/, 'no command' );
    like( dies { syscmd(undef) }, qr/must be defined/, 'undefined command' );
    like(
        dies { syscmd( $perl, undef ) },
        qr/cmd array cannot contain undef elements/,
        'undef command element'
    );
    like(
        dies { syscmd( $perl, {}, {} ) },
        qr/only a single hashref allowed/,
        'multiple option hashrefs'
    );
    like(
        dies { syscmd('no_command_x77328efe') },
        qr/^command not found/,
        'unresolvable command'
    );
    like(
        dies { syscmd(__FILE__) },
        qr/^command not executable/,
        'non-executable command'
    );
    like(
        dies { syscmd( File::Spec->catdir( $dir, 'missing' ) ) },
        qr/^command not executable/,
        'non-executable path'
    );
    like(
        dies {
            syscmd( $perl, { dir => File::Spec->catdir( $dir, 'nothere' ) } )
        },
        qr/directory not found/,
        'missing working directory'
    );
    like(
        dies { syscmd( $perl, { env => [] } ) },
        qr/env must be HASHREF/,
        'env must be a hashref'
    );
    like(
        dies { syscmd( $perl, { encoding => 'not-an-encoding' } ) },
        qr/Unknown Encoding/,
        'unknown encoding'
    );
};

subtest 'unexpected options' => sub {
    like(
        warning { syscmd( $perl, { bogus => 1 } ) },
        qr/unexpected argument 'bogus'/,
        'unknown option warns'
    );
    like(
        warning {
            syscmd( $perl, { mock => sub { 1 } } )
        },
        qr/unexpected argument 'mock'/,
        'removed mock option is just an unknown option'
    );
};

done_testing();
