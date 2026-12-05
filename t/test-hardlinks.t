# Test that perltidy does not write through a hard link when it creates an
# output file whose name it makes up itself (.tdy, .ERR, .LOG, .html).
# Like a symbolic link (see t/test-symlinks.t), a hard link to another
# file, planted in a shared directory, could otherwise make perltidy
# overwrite that file: some systems let anyone make a hard link to a file
# owned by someone else.
use strict;
use warnings;
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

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

sub link_count {
    my ($name) = @_;
    return ( stat($name) )[3];
}

write_file( "$dir/probe", q{} );
if ( !eval { link( "$dir/probe", "$dir/probe-link" ) }
    || link_count("$dir/probe") != 2 )
{
    plan skip_all => 'hard links are not supported or not counted';
}
plan tests => 10;

sub run_perltidy {
    my (@args) = @_;
    my $stderr_string;
    my $err = Perl::Tidy::perltidy(
        argv   => [ '-npro', @args ],
        stderr => \$stderr_string,
    );
    return $err;
} ## end sub run_perltidy

my $good_code = "my \$x=1;\n";
my $bad_code  = "my \$x = (1;\n";
my $victim    = "victim\n";

# The output file is a hard link to another file: perltidy stops with an
# error rather than write to it
foreach my $case ( [ 'tdy', [] ], [ 'LOG', ['-log'] ], [ 'html', ['-html'] ] ) {
    my ( $ext, $rargs ) = @{$case};
    write_file( "$dir/$ext.pl",     $good_code );
    write_file( "$dir/victim-$ext", $victim );
    link( "$dir/victim-$ext", "$dir/$ext.pl.$ext" ) or die "link: $!\n";
    my $err = run_perltidy( @{$rargs}, "$dir/$ext.pl" );
    ok( $err, ".$ext hard link: error" );
    is( read_file("$dir/victim-$ext"),
        $victim, ".$ext hard link: other file unchanged" );
}

# An old .ERR file is removed, so that a new one is written instead
write_file( "$dir/e.pl",       $bad_code );
write_file( "$dir/victim-ERR", $victim );
link( "$dir/victim-ERR", "$dir/e.pl.ERR" ) or die "link: $!\n";
run_perltidy("$dir/e.pl");
is( read_file("$dir/victim-ERR"),
    $victim, '.ERR hard link: other file unchanged' );
is( link_count("$dir/e.pl.ERR"), 1, '.ERR hard link: new file written' );

# An existing output file which is not a link is still rewritten
write_file( "$dir/m.pl",     $good_code );
write_file( "$dir/m.pl.tdy", "old and longer contents\n" x 3 );
my $err = run_perltidy("$dir/m.pl");
ok( !$err, 'existing .tdy: no error' );
is( read_file("$dir/m.pl.tdy"), "my \$x = 1;\n", 'existing .tdy: rewritten' );
