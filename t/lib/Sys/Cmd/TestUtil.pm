package Sys::Cmd::TestUtil;
use v5.18;
use warnings;

use Cwd            qw[abs_path cwd];
use Encode::Locale qw[$ENCODING_LOCALE];
use Exporter       qw[import];
use File::Spec;
use File::Temp qw[tempdir];
use IO::Handle;

our @EXPORT_OK = qw[
  fake_process
  info_cmd
  no_utf8
  project_root
  temp_dir
];

sub project_root { cwd() }

sub info_cmd {
    return ( $^X, File::Spec->catfile( project_root(), 't', 'info.pl' ) );
}

sub no_utf8 { $ENCODING_LOCALE !~ /UTF-8/ }

sub temp_dir { abs_path( tempdir( CLEANUP => 1 ) ) }

sub fake_process {
    my (%args) = @_;
    require Sys::Cmd::Process;

    return Sys::Cmd::Process->new(
        cmd    => $args{cmd} // ['fake-command'],
        pid    => exists $args{pid} ? $args{pid} : 0,
        stdin  => $args{stdin}  // IO::Handle->new,
        stdout => $args{stdout} // IO::Handle->new,
        stderr => $args{stderr} // IO::Handle->new,
    );
}

1;
