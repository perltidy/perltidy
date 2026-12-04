# Test that perltidy does not write through a symbolic link when it creates
# an output file whose name it makes up itself (.tdy, .ERR, .LOG, .bak,
# .DEBUG, .TEE, .html), nor the style sheet of -html -css.
# Such a link, planted in a shared or untrusted directory, could otherwise
# make perltidy create or overwrite any file (see CVE-2016-10374).
# An output file named by the user, with -o or a perltidy() parameter, may
# still be a symbolic link.
use strict;
use warnings;
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

if ( !eval { symlink( q{}, q{} ); 1 } ) {
    plan skip_all => 'symbolic links are not supported';
}
plan tests => 23;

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
    my (@args) = @_;
    my $stderr_string;
    my $err = Perl::Tidy::perltidy(
        argv   => [ '-npro', @args ],
        stderr => \$stderr_string,
    );
    return $err;
}

my $good_code = "my \$x=1;\n";
my $bad_code  = "my \$x = (1;\n";

# .tdy output file
write_file( "$dir/a.pl", $good_code );
symlink( "$dir/target-a", "$dir/a.pl.tdy" ) or die "symlink: $!\n";
my $err = run_perltidy("$dir/a.pl");
ok( $err,                '.tdy symlink: perltidy reports an error' );
ok( !-e "$dir/target-a", '.tdy symlink: target not created' );

# .ERR file
write_file( "$dir/b.pl", $bad_code );
symlink( "$dir/target-b", "$dir/b.pl.ERR" ) or die "symlink: $!\n";
run_perltidy("$dir/b.pl");
ok( !-e "$dir/target-b", '.ERR symlink: target not created' );
ok(
    !-l "$dir/b.pl.ERR" && -f "$dir/b.pl.ERR",
    '.ERR symlink: replaced by a regular file'
);

# .LOG file
write_file( "$dir/c.pl", $good_code );
symlink( "$dir/target-c", "$dir/c.pl.LOG" ) or die "symlink: $!\n";
run_perltidy( '-log', "$dir/c.pl" );
ok( !-e "$dir/target-c", '.LOG symlink: target not created' );
ok( -f "$dir/c.pl.tdy",  '.LOG symlink: formatted output still written' );

# -b with the default -bm=copy
write_file( "$dir/d.pl", $good_code );
symlink( "$dir/target-d", "$dir/d.pl.bak" ) or die "symlink: $!\n";
run_perltidy( '-b', "$dir/d.pl" );
ok( !-e "$dir/target-d", '-bm=copy .bak symlink: target not created' );
ok(
    !-l "$dir/d.pl.bak" && -f "$dir/d.pl.bak",
    '-bm=copy .bak symlink: replaced by a regular file'
);
is( read_file("$dir/d.pl.bak"),
    $good_code, '-bm=copy: backup holds the original code' );

# -b with -bm=move
write_file( "$dir/e.pl", $good_code );
symlink( "$dir/target-e", "$dir/e.pl.bak" ) or die "symlink: $!\n";
run_perltidy( '-b', '-bm=move', "$dir/e.pl" );
ok( !-e "$dir/target-e", '-bm=move .bak symlink: target not created' );
is( read_file("$dir/e.pl.bak"),
    $good_code, '-bm=move: backup holds the original code' );

# A symbolic link given with -o is still followed
write_file( "$dir/f.pl", $good_code );
symlink( "$dir/target-f", "$dir/f-link" ) or die "symlink: $!\n";
$err = run_perltidy( "$dir/f.pl", '-o', "$dir/f-link" );
ok( !$err,              '-o symlink: no error' );
ok( -l "$dir/f-link",   '-o symlink: link kept' );
ok( -f "$dir/target-f", '-o symlink: target written' );

# .DEBUG, .TEE and .html files
my $commented_code = "# comment\nmy \$x=1;\n";
foreach my $case (
    [ 'DEBUG', 'g.pl', 'g.pl.DEBUG', '-D' ],
    [ 'TEE',   'h.pl', 'h.pl.TEE',   '-tac' ],
    [ 'html',  'i.pl', 'i.pl.html',  '-html' ],
  )
{
    my ( $name, $file, $link, $flag ) = @{$case};
    write_file( "$dir/$file", $commented_code );
    symlink( "$dir/target-$name", "$dir/$link" ) or die "symlink: $!\n";
    run_perltidy( $flag, "$dir/$file" );
    ok( !-e "$dir/target-$name", ".$name symlink: target not created" );
}

# A symbolic link given as a file name to perltidy() is still followed
foreach my $param (qw( destination logfile teefile debugfile )) {
    my $link   = "$dir/$param-link";
    my $target = "$dir/target-$param";
    symlink( $target, $link ) or die "symlink: $!\n";
    my ( $destination, $stderr_string );
    my $err = Perl::Tidy::perltidy(
        argv        => '-npro -g -tac -D',
        source      => \$commented_code,
        destination => \$destination,
        stderr      => \$stderr_string,
        $param      => $link,
    );
    ok( !$err && -l $link && -s $target,
        "$param parameter symlink: target written" );
}

# A symbolic link given with -o and -html is still followed
write_file( "$dir/j.pl", $good_code );
symlink( "$dir/target-j", "$dir/j-link" ) or die "symlink: $!\n";
$err = run_perltidy( '-html', "$dir/j.pl", '-o', "$dir/j-link" );
ok( !$err && -l "$dir/j-link" && -s "$dir/target-j",
    '-html -o symlink: target written' );

# The style sheet of -html -css is not written through a symbolic link,
# which counts as an existing file even if its target does not exist
write_file( "$dir/k.pl", $good_code );
symlink( "$dir/target-css", "$dir/css-link" ) or die "symlink: $!\n";
$err = run_perltidy( '-html', "-css=$dir/css-link", "$dir/k.pl" );
ok( !$err && !-e "$dir/target-css", '-css symlink: target not written' );
