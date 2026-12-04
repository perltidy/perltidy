# Test that the --memoize cache of the command line does not return stale
# or modified options (git #224): after a change of directory or an edit of
# the profile, and after a call which modifies the options.
use strict;
use warnings;
use Cwd        qw( getcwd );
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

plan tests => 5;

my $cwd = getcwd();
my $dir = tempdir( CLEANUP => 1 );
local $ENV{HOME} = $dir;
local $ENV{PERLTIDY};
delete $ENV{PERLTIDY};

sub write_file {
    my ( $name, $text ) = @_;
    open( my $fh, '>', $name ) or die "cannot write '$name': $!\n";
    print {$fh} $text;
    close($fh) or die "cannot close '$name': $!\n";
    return;
}

# Return the indentation given by the profile of the current directory
sub indentation {
    my $source = "if (\$x) {\nfoo();\n}\n";
    my $output;
    Perl::Tidy::perltidy(
        argv        => q{},
        source      => \$source,
        destination => \$output,
    );
    my ($indent) = $output =~ /^( *)foo/m;
    return length($indent);
}

foreach my $sub (qw( p1 p2 )) {
    mkdir("$dir/$sub") or die "cannot create '$dir/$sub': $!\n";
}
write_file( "$dir/p1/.perltidyrc", "-i=8\n" );
write_file( "$dir/p2/.perltidyrc", "-i=2\n" );

chdir("$dir/p1") or die "cannot chdir: $!\n";
my $indent_p1 = indentation();
chdir("$dir/p2") or die "cannot chdir: $!\n";
my $indent_p2 = indentation();
is( "$indent_p1 $indent_p2", '8 2', 'profile of each directory' );

write_file( "$dir/p2/.perltidyrc", "-i=3\n-l=70\n" );
is( indentation(), 3, 'edited profile' );

# A call with a formatter must not break the next call
package MyFormatter;
sub new        { return bless {}, shift }
sub write_line { return }

package main;
my $source = "my \$x=1;\n";
my ( $output, $stderr_string );
Perl::Tidy::perltidy(
    argv        => '-npro',
    source      => \$source,
    destination => \$output,
    formatter   => MyFormatter->new(),
);
my $err = Perl::Tidy::perltidy(
    argv        => '-npro',
    source      => \$source,
    destination => \$output,
    stderr      => \$stderr_string,
);
ok( !$err && $output eq "my \$x = 1;\n", 'call after a formatter call' );

# -bext=/ deletes the backup every time
my @deleted;
foreach my $n ( 1, 2 ) {
    write_file( 'x.pl', "my   \$x=1;\n" );
    Perl::Tidy::perltidy( argv => '-npro -b -bext=/ x.pl' );
    push @deleted, !-e 'x.pl.bak';
    unlink('x.pl.bak');
}
ok( $deleted[0], '-bext=/: backup deleted on the first call' );
ok( $deleted[1], '-bext=/: backup deleted on the second call' );

chdir($cwd) or die "cannot chdir back to '$cwd': $!\n";
