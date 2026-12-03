# Test that perltidy -b writes the formatted code only to the file which it
# read: another user able to write to its directory could replace it, for
# instance with a symbolic link to another file, while it is being
# formatted.  The postfilter, called after formatting and before writing,
# plays that user here.  Also test that -b still follows an input file
# which is a symbolic link, and keeps the permissions and the
# modification time of the input file.
use strict;
use warnings;
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

if ( !eval { symlink( q{}, q{} ); 1 } ) {
    plan skip_all => 'symbolic links are not supported';
}
plan tests => 24;

my $dir = tempdir( CLEANUP => 1 );

sub write_file {
    my ( $name, $text ) = @_;
    open( my $fh, '>', $name ) or die "cannot write '$name': $!\n";
    print {$fh} $text;
    close($fh) or die "cannot close '$name': $!\n";
    return;
}

sub read_file {
    my ($name) = @_;
    open( my $fh, '<', $name ) or die "cannot read '$name': $!\n";
    local $/ = undef;
    my $text = <$fh>;
    close($fh);
    return $text;
}

sub run_perltidy {
    my ( $postfilter, @args ) = @_;
    my $stderr_string = q{};
    my $err           = Perl::Tidy::perltidy(
        argv       => [ '-npro', @args ],
        stderr     => \$stderr_string,
        postfilter => $postfilter,
    );
    return ( $err, $stderr_string );
}

sub mode_of {
    my ($name) = @_;
    return ( stat($name) )[2] & oct(7777);
}

my $code      = "my \$x=1;\n";
my $tidy_code = "my \$x = 1;\n";
my $other     = "other file\n";

foreach my $method (qw( copy move )) {

    # The input file is replaced by a symbolic link to another file
    write_file( "$dir/a-$method.pl",  $code );
    write_file( "$dir/other-$method", $other );
    my $replace_by_link = sub {
        unlink("$dir/a-$method.pl") or die "unlink: $!\n";
        symlink( "$dir/other-$method", "$dir/a-$method.pl" )
          or die "symlink: $!\n";
        return $_[0];
    };
    my ( $err, $stderr ) =
      run_perltidy( $replace_by_link, '-b', "-bm=$method",
        "$dir/a-$method.pl" );
    is( read_file("$dir/other-$method"),
        $other, "-bm=$method, input replaced by a link: target unchanged" );
    ok( $err, "-bm=$method, input replaced by a link: error" );
    like(
        $stderr,
        qr/was replaced by another file/,
        "-bm=$method, input replaced by a link: message"
    );

    # An input file which is a symbolic link is followed
    write_file( "$dir/target-c-$method", $code );
    symlink( "$dir/target-c-$method", "$dir/c-$method.pl" )
      or die "symlink: $!\n";
    ( $err, $stderr ) =
      run_perltidy( undef, '-b', "-bm=$method", "$dir/c-$method.pl" );
    ok( -l "$dir/c-$method.pl", "-bm=$method, input link: still a link" );
    is( read_file("$dir/target-c-$method"),
        $tidy_code, "-bm=$method, input link: target formatted" );
    is( read_file("$dir/c-$method.pl.bak"),
        $code, "-bm=$method, input link: backup holds the original code" );

    # ... but not if it is changed to point to another file
    write_file( "$dir/target-d-$method", $code );
    write_file( "$dir/other-d-$method",  $other );
    symlink( "$dir/target-d-$method", "$dir/d-$method.pl" )
      or die "symlink: $!\n";
    my $repoint_link = sub {
        unlink("$dir/d-$method.pl") or die "unlink: $!\n";
        symlink( "$dir/other-d-$method", "$dir/d-$method.pl" )
          or die "symlink: $!\n";
        return $_[0];
    };
    ( $err, $stderr ) =
      run_perltidy( $repoint_link, '-b', "-bm=$method", "$dir/d-$method.pl" );
    ok( $err, "-bm=$method, input link changed: error" );
    like(
        $stderr,
        qr/was replaced by another file/,
        "-bm=$method, input link changed: message"
    );
    is( read_file("$dir/other-d-$method"),
        $other, "-bm=$method, input link changed: new target unchanged" );

    # Permissions and modification time of the input file are kept.  The
    # mode is compared with the one the file gets, as Windows only keeps
    # its read-only flag (0640 becomes 0666 there).
    write_file( "$dir/e-$method.pl", $code );
    chmod( oct(640), "$dir/e-$method.pl" ) or die "chmod: $!\n";
    my $mode  = mode_of("$dir/e-$method.pl");
    my $mtime = time() - 3600;
    utime( $mtime, $mtime, "$dir/e-$method.pl" ) or die "utime: $!\n";
    ( $err, $stderr ) =
      run_perltidy( undef, '-b', "-bm=$method", "$dir/e-$method.pl" );
    is( mode_of("$dir/e-$method.pl"),
        $mode, "-bm=$method: permissions of the input file kept" );
    is( ( stat("$dir/e-$method.pl.bak") )[9],
        $mtime, "-bm=$method: modification time of the backup kept" );
}

# With -bm=copy, the input file is replaced by another file
write_file( "$dir/b.pl",  $code );
write_file( "$dir/b.new", $other );
my $replace_by_file = sub {
    rename( "$dir/b.new", "$dir/b.pl" ) or die "rename: $!\n";
    return $_[0];
};
my ( $err, $stderr ) = run_perltidy( $replace_by_file, '-b', "$dir/b.pl" );
ok( $err, '-bm=copy, input replaced by a file: error' );
is( read_file("$dir/b.pl"),
    $other, '-bm=copy, input replaced by a file: new file unchanged' );
