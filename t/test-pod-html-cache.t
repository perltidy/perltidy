# Test that perltidy -html, when the pod is formatted with Pod::Html, does
# not let Pod::Html write its cache file, pod2htmd.tmp, in the current
# directory: a symbolic link of that name, shipped with some code, could
# otherwise make it write to another file.  --cachedir is ignored with a
# warning in a configuration file, and still works on the command line.
use strict;
use warnings;
use Cwd        ();
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

if ( !eval { require Pod::Html; 1 } ) {
    plan skip_all => 'Pod::Html is not available';
}
plan tests => 9;

my $dir = tempdir( CLEANUP => 1 );

sub write_file {
    my ( $name, $text ) = @_;
    open( my $fh, '>', $name ) or die "cannot write '$name': $!\n";
    print {$fh} $text;
    close($fh) or die "cannot close '$name': $!\n";
    return;
} ## end sub write_file

sub read_file {
    my ($name) = @_;
    open( my $fh, '<', $name ) or die "cannot read '$name': $!\n";
    local $/ = undef;
    my $text = <$fh>;
    close($fh);
    return $text;
} ## end sub read_file

my $code = "my \$x=1;\n\n=head1 NAME\n\ntool - a tool\n\n=cut\n";
write_file( "$dir/a.pl", $code );

# Run perltidy in $dir, where Pod::Html would write its cache by default
sub run_perltidy {
    my ( $perltidyrc, @args ) = @_;
    my $stderr_string = q{};
    my $cwd           = Cwd::getcwd();
    chdir($dir) or die "cannot change to '$dir': $!\n";
    my $err = Perl::Tidy::perltidy(
        argv       => [ '-html', '-upf=Pod::Html', @args, 'a.pl' ],
        perltidyrc => \$perltidyrc,
        stderr     => \$stderr_string,
    );
    chdir($cwd) or die "cannot change to '$cwd': $!\n";
    return ( $err, $stderr_string );
} ## end sub run_perltidy

# A symbolic link named pod2htmd.tmp to another file is not written through
SKIP: {
    my $victim = "victim\n";
    write_file( "$dir/victim", $victim );
    if ( !eval { symlink( 'victim', "$dir/pod2htmd.tmp" ) } ) {
        skip 'symbolic links are not supported', 4;
    }
    my ( $err, $stderr ) = run_perltidy(q{});
    ok( !$err, 'pod2htmd.tmp symlink: no error' );
    is( $stderr, q{}, 'pod2htmd.tmp symlink: no warning' );
    is( read_file("$dir/victim"),
        $victim, 'pod2htmd.tmp symlink: other file unchanged' );
    like( read_file("$dir/a.pl.html"),
        qr/a tool/, 'pod2htmd.tmp symlink: pod formatted' );
    unlink("$dir/pod2htmd.tmp");
}

# No cache file is left in the current directory; older versions of
# Pod::Html also wrote pod2htmi.tmp
run_perltidy(q{});
ok( !-e "$dir/pod2htmd.tmp", 'no pod2htmd.tmp in the current directory' );
ok( !-e "$dir/pod2htmi.tmp", 'no pod2htmi.tmp in the current directory' );

# --cachedir in a config file is ignored
mkdir("$dir/cache") or die "cannot create '$dir/cache': $!\n";
my ( undef, $stderr ) = run_perltidy("-cachedir=$dir/cache\n");
like(
    $stderr,
    qr/ignoring --cachedir in config file/,
    '--cachedir in a config file: warning'
);
ok( !-e "$dir/cache/pod2htmd.tmp", '--cachedir in a config file: ignored' );

# --cachedir still works on the command line
run_perltidy( q{}, "-cachedir=$dir/cache" );
ok( -f "$dir/cache/pod2htmd.tmp", '--cachedir on the command line' );
