# Test that -ame does not add an else block to an if-elsif chain which may
# give the value of its block (git #285): when no branch is taken, the
# chain returns the value of its last condition, and an empty else block
# would change it.  The else block is still added to a chain whose value
# is not used.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my @cases = (
    {
        name   => 'value of a block',
        params => [qw( -ame -wme )],
        source => <<'EOS',
sub size_name {
    my ($n) = @_;
    if    ( $n > 100 ) { 'large' }
    elsif ( $n > 10 )  { 'medium' }
}

sub nested {
    my ($n) = @_;
    if ($n) {
        if    ( $n > 100 ) { 'large' }
        elsif ( $n > 10 )  { 'medium' }
    }
    else { 'zero' }
}
my @names = map {
    if    ( $_ > 100 ) { 'large' }
    elsif ( $_ > 10 )  { 'medium' }
} @list;
EOS
        expect => <<'EOS',
sub size_name {
    my ($n) = @_;
    if    ( $n > 100 ) { 'large' }
    elsif ( $n > 10 )  { 'medium' }
}

sub nested {
    my ($n) = @_;
    if ($n) {
        if    ( $n > 100 ) { 'large' }
        elsif ( $n > 10 )  { 'medium' }
    }
    else { 'zero' }
}
my @names = map {
    if    ( $_ > 100 ) { 'large' }
    elsif ( $_ > 10 )  { 'medium' }
} @list;
EOS
        messages => [
            qr/^4: No else block \(-ame does not add one: /m,
            qr/^11: No else block \(-ame does not add one: /m,
            qr/^17: No else block \(-ame does not add one: /m,
        ],
    },
    {
        name   => 'value not used',
        params => [qw( -ame -wme )],
        source => <<'EOS',
for my $n (@list) {
    if    ( $n > 100 ) { print "large\n" }
    elsif ( $n > 10 )  { print "medium\n" }
}

sub followed {
    if    ($a) { print "a\n" }
    elsif ($b) { print "b\n" }
    return 1;
}
if    ($a) { print "a\n" }
elsif ($b) { print "b\n" }
EOS
        expect => <<'EOS',
for my $n (@list) {
    if    ( $n > 100 ) { print "large\n" }
    elsif ( $n > 10 )  { print "medium\n" }
    else {
        ##FIXME - added with perltidy -ame
    }
}

sub followed {
    if    ($a) { print "a\n" }
    elsif ($b) { print "b\n" }
    else {
        ##FIXME - added with perltidy -ame
    }
    return 1;
}
if    ($a) { print "a\n" }
elsif ($b) { print "b\n" }
else {
    ##FIXME - added with perltidy -ame
}
EOS
        messages => [
            qr/^3: Adding missing else block\n/m,
            qr/^8: Adding missing else block\n/m,
            qr/^12: Adding missing else block\n/m,
        ],
    },
);

plan tests => 5 * @cases;

sub tidy {
    my ( $input, @params ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @params ],
        source      => \$input,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return ( $output, $errorfile_string );
} ## end sub tidy

foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my ( $first, $errors ) = tidy( $case->{source}, @params );
    my ($second) = tidy( $first, @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $case->{expect}, "$case->{name}: second run" );
    foreach my $message ( @{ $case->{messages} } ) {
        like( $errors, $message, "$case->{name}: message" );
    }
}
